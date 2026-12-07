use std::{collections::HashSet, ops::Range};

use crate::parser::{ParsedLink, ParsedLinkSourceContext};

pub const DEFAULT_PLAIN_LINK_PROTOCOLS: &[&str] = &[
    "http",
    "https",
    "file",
    "file+sys",
    "file+emacs",
    "ftp",
    "attachment",
    "bbdb",
    "docview",
    "doi",
    "gnus",
    "rmail",
    "mhe",
    "help",
    "id",
    "info",
    "irc",
    "mailto",
    "news",
    "shortdoc",
];

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkScannerConfig {
    pub plain_link_protocols: Vec<String>,
}

impl Default for LinkScannerConfig {
    fn default() -> Self {
        Self {
            plain_link_protocols: DEFAULT_PLAIN_LINK_PROTOCOLS
                .iter()
                .map(|protocol| (*protocol).to_string())
                .collect(),
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct LinkScanContext {
    pub ignored_byte_ranges: Vec<Range<usize>>,
}

#[derive(Debug, Default)]
pub struct LinkScanner;

impl LinkScanner {
    pub fn new() -> Self {
        Self
    }

    pub fn scan(
        &self,
        content: &str,
        config: &LinkScannerConfig,
        context: &LinkScanContext,
    ) -> Vec<ParsedLink> {
        scan_with_protocols(
            content,
            &normalized_protocols(&config.plain_link_protocols),
            context.ignored_byte_ranges.clone(),
        )
    }
}

/// `LinkScanner::scan` for callers that already hold the lowercased protocol set (see
/// `plain_link_protocol_set`) and can hand over the ignored ranges.
pub(super) fn scan_with_protocols(
    content: &str,
    enabled_protocols: &HashSet<String>,
    ignored_byte_ranges: Vec<Range<usize>>,
) -> Vec<ParsedLink> {
    let bytes = content.as_bytes();
    let mut links = Vec::new();
    let mut offset = 0;
    let mut line = 1;
    let mut ignored = IgnoredRanges::new(ignored_byte_ranges);

    while offset < bytes.len() {
        if let Some(range_end) = ignored.end_at(offset) {
            line += newline_count(&bytes[offset..range_end]) as u32;
            offset = range_end;
            continue;
        }

        if bytes[offset] == b'[' && bytes.get(offset + 1) == Some(&b'[') {
            if let Some(link) = try_parse_bracket_link(content, offset, line, enabled_protocols) {
                offset = link.byte_end;
                links.push(link);
                continue;
            }
        }

        if bytes[offset] == b'<' {
            if let Some(link) = try_parse_angle_link(content, offset, line) {
                offset = link.byte_end;
                links.push(link);
                continue;
            }
        }

        if let Some(link) = try_parse_plain_link(content, offset, line, enabled_protocols) {
            offset = link.byte_end;
            links.push(link);
            continue;
        }

        let char_len = content[offset..]
            .chars()
            .next()
            .expect("offset should remain on a char boundary")
            .len_utf8();
        if bytes[offset] == b'\n' {
            line += 1;
        }
        offset += char_len;
    }

    links
}

pub fn scan_links(
    content: &str,
    config: &LinkScannerConfig,
    context: &LinkScanContext,
) -> Vec<ParsedLink> {
    LinkScanner::new().scan(content, config, context)
}

/// Where a link that starts at a given offset ends, for callers that read running text
/// and must step over links (`inline_scanner`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct LinkExtent {
    pub(super) end: usize,
    /// The target with its escapes resolved.
    pub(super) logical_target: String,
    pub(super) description: Option<Range<usize>>,
}

/// The plain link protocols of `config`, lowercased, as `plain_link_at` wants them.
pub(super) fn plain_link_protocol_set(config: &LinkScannerConfig) -> HashSet<String> {
    normalized_protocols(&config.plain_link_protocols)
}

/// The bracket link `[[target][description]]` that starts at `offset`.
pub(super) fn bracket_link_at(content: &str, offset: usize) -> Option<LinkExtent> {
    let line_end = line_end_offset(content, offset);
    let parsed = parse_bracket_link_ranges(content, offset, line_end)?;
    let logical_target = decode_org_link_target(&content[parsed.target_range.clone()])?;
    Some(LinkExtent {
        end: parsed.byte_end,
        logical_target,
        description: parsed.description_range,
    })
}

fn try_parse_bracket_link(
    content: &str,
    offset: usize,
    line: u32,
    enabled_protocols: &HashSet<String>,
) -> Option<ParsedLink> {
    let line_end = line_end_offset(content, offset);
    let parsed = parse_bracket_link_ranges(content, offset, line_end)?;
    let raw_target = content[parsed.target_range.clone()].to_string();
    let logical_target = decode_org_link_target(&raw_target)?;
    let raw_description = parsed
        .description_range
        .as_ref()
        .map(|range| content[range.clone()].to_string());
    let (link_type, path, search_option) =
        classify_bracket_target(&logical_target, enabled_protocols);

    Some(ParsedLink {
        source_context: ParsedLinkSourceContext::Normal,
        format: "bracket".to_string(),
        raw: content[offset..parsed.byte_end].to_string(),
        raw_target,
        logical_target,
        raw_description,
        link_type,
        path,
        search_option,
        byte_start: offset,
        byte_end: parsed.byte_end,
        target_byte_start: parsed.target_range.start,
        target_byte_end: parsed.target_range.end,
        description_byte_start: parsed.description_range.as_ref().map(|range| range.start),
        description_byte_end: parsed.description_range.as_ref().map(|range| range.end),
        line,
    })
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct ParsedBracketLinkRanges {
    byte_end: usize,
    target_range: Range<usize>,
    description_range: Option<Range<usize>>,
}

fn parse_bracket_link_ranges(
    content: &str,
    offset: usize,
    line_end: usize,
) -> Option<ParsedBracketLinkRanges> {
    let bytes = content.as_bytes();
    let target_start = offset.checked_add(2)?;
    let mut cursor = target_start;

    while cursor < line_end {
        match bytes[cursor] {
            b'[' if !byte_is_escaped(bytes, target_start, cursor) => return None,
            b']' if !byte_is_escaped(bytes, target_start, cursor) => {
                if cursor == target_start {
                    return None;
                }
                match bytes.get(cursor + 1).copied() {
                    Some(b']') => {
                        return Some(ParsedBracketLinkRanges {
                            byte_end: cursor + 2,
                            target_range: target_start..cursor,
                            description_range: None,
                        })
                    }
                    Some(b'[') => {
                        let description_start = cursor + 2;
                        let relative_end = content[description_start..line_end].find("]]")?;
                        let description_end = description_start + relative_end;
                        if description_end == description_start {
                            return None;
                        }
                        return Some(ParsedBracketLinkRanges {
                            byte_end: description_end + 2,
                            target_range: target_start..cursor,
                            description_range: Some(description_start..description_end),
                        });
                    }
                    _ => return None,
                }
            }
            _ => cursor += 1,
        }
    }

    None
}

fn byte_is_escaped(bytes: &[u8], lower_bound: usize, offset: usize) -> bool {
    let mut cursor = offset;
    while cursor > lower_bound && bytes[cursor - 1] == b'\\' {
        cursor -= 1;
    }
    (offset - cursor) % 2 == 1
}

fn decode_org_link_target(raw_target: &str) -> Option<String> {
    let bytes = raw_target.as_bytes();
    let mut decoded = String::with_capacity(raw_target.len());
    let mut cursor = 0;
    while cursor < bytes.len() {
        if bytes[cursor] != b'\\' {
            let ch = raw_target[cursor..].chars().next()?;
            decoded.push(ch);
            cursor += ch.len_utf8();
            continue;
        }
        let run_start = cursor;
        while cursor < bytes.len() && bytes[cursor] == b'\\' {
            cursor += 1;
        }
        let slash_count = cursor - run_start;
        match bytes.get(cursor).copied() {
            Some(bracket @ (b'[' | b']')) => {
                decoded.extend(std::iter::repeat_n('\\', slash_count / 2));
                if slash_count % 2 == 1 {
                    decoded.push(bracket as char);
                    cursor += 1;
                }
            }
            None if slash_count % 2 == 0 => {
                decoded.extend(std::iter::repeat_n('\\', slash_count / 2));
            }
            None => return None,
            _ => decoded.extend(std::iter::repeat_n('\\', slash_count)),
        }
    }
    Some(decoded)
}

fn try_parse_angle_link(content: &str, offset: usize, line: u32) -> Option<ParsedLink> {
    let line_end = line_end_offset(content, offset);
    let slice = &content[offset..line_end];
    let close = slice.find('>')?;
    if close == 0 {
        return None;
    }

    let byte_end = offset + close + 1;
    let raw_target = &content[offset + 1..byte_end - 1];
    let (link_type, path) = split_explicit_type(raw_target)?;
    let (path, search_option) = finalize_explicit_target(&link_type, path);

    Some(ParsedLink {
        source_context: ParsedLinkSourceContext::Normal,
        format: "angle".to_string(),
        raw: content[offset..byte_end].to_string(),
        raw_target: raw_target.to_string(),
        logical_target: raw_target.to_string(),
        raw_description: None,
        link_type,
        path,
        search_option,
        byte_start: offset,
        byte_end,
        target_byte_start: offset + 1,
        target_byte_end: byte_end - 1,
        description_byte_start: None,
        description_byte_end: None,
        line,
    })
}

fn try_parse_plain_link(
    content: &str,
    offset: usize,
    line: u32,
    enabled_protocols: &HashSet<String>,
) -> Option<ParsedLink> {
    // Most offsets are no link start: reject them without looking at the rest of the line.
    // Protocol characters never include `:` or a line break, so the protocol is the run of
    // them from `offset` and the first `:` of the line must follow it directly.
    let bytes = content.as_bytes();
    if !protocol_char(bytes[offset]) {
        return None;
    }
    if !plain_link_has_valid_left_boundary(content, offset) {
        return None;
    }
    let colon = bytes[offset..]
        .iter()
        .position(|byte| !protocol_char(*byte))?;
    if bytes[offset + colon] != b':' {
        return None;
    }

    let line_end = line_end_offset(content, offset);
    let slice = &content[offset..line_end];
    let protocol = &slice[..colon];
    if !protocol_is_enabled(enabled_protocols, protocol) {
        return None;
    }
    let normalized = protocol.to_ascii_lowercase();

    let end = plain_link_candidate_end(slice, colon);

    if end <= colon + 1 {
        return None;
    }

    let trimmed_end = trim_plain_link_end(&slice[..end]);
    if trimmed_end <= colon + 1 {
        return None;
    }

    let byte_end = offset + trimmed_end;
    let raw = &content[offset..byte_end];
    let (path, search_option) =
        finalize_explicit_target(&normalized, raw[protocol.len() + 1..].to_string());

    Some(ParsedLink {
        source_context: ParsedLinkSourceContext::Normal,
        format: "plain".to_string(),
        raw: raw.to_string(),
        raw_target: raw.to_string(),
        logical_target: raw.to_string(),
        raw_description: None,
        link_type: normalized,
        path,
        search_option,
        byte_start: offset,
        byte_end,
        target_byte_start: offset,
        target_byte_end: byte_end,
        description_byte_start: None,
        description_byte_end: None,
        line,
    })
}

fn classify_bracket_target(
    target: &str,
    enabled_protocols: &HashSet<String>,
) -> (String, String, Option<String>) {
    // Org: `TYPE:PATH` needs a registered type. A dotted prefix such as the file name in
    // `test.org::Heading` is never one unless the project configures it as a protocol.
    if let Some((link_type, path)) = split_explicit_type(target)
        .filter(|(link_type, _)| !link_type.contains('.') || enabled_protocols.contains(link_type))
    {
        let (path, search_option) = finalize_explicit_target(&link_type, path);
        return (link_type, path, search_option);
    }

    if target.starts_with("./")
        || target.starts_with("../")
        || target.starts_with("~/")
        || target.starts_with('/')
    {
        let (path, search_option) = split_search_option(target.to_string());
        return ("file".to_string(), path, search_option);
    }

    if target.starts_with('#') {
        return (
            "custom-id".to_string(),
            target.trim_start_matches('#').to_string(),
            None,
        );
    }

    ("fuzzy".to_string(), target.to_string(), None)
}

fn link_type_is_file_like(link_type: &str) -> bool {
    matches!(link_type, "file" | "file+sys" | "file+emacs")
}

fn finalize_explicit_target(link_type: &str, path: String) -> (String, Option<String>) {
    if link_type_is_file_like(link_type) {
        split_search_option(path)
    } else {
        (path, None)
    }
}

fn split_search_option(path: String) -> (String, Option<String>) {
    match path.split_once("::") {
        Some((path, search_option)) => (path.to_string(), Some(search_option.to_string())),
        None => (path, None),
    }
}

fn split_explicit_type(raw_target: &str) -> Option<(String, String)> {
    let (prefix, path) = raw_target.split_once(':')?;
    if prefix.is_empty() || !prefix.bytes().all(protocol_char) {
        return None;
    }
    Some((prefix.to_ascii_lowercase(), path.to_string()))
}

fn normalized_protocols(protocols: &[String]) -> HashSet<String> {
    protocols
        .iter()
        .map(|protocol| protocol.to_ascii_lowercase())
        .collect()
}

/// Whether the lowercased `protocol` (ASCII protocol characters only) is in the set, without
/// allocating for the usual short protocol.
pub(super) fn protocol_is_enabled(enabled_protocols: &HashSet<String>, protocol: &str) -> bool {
    const MAX_STACK_PROTOCOL: usize = 32;
    if protocol.len() > MAX_STACK_PROTOCOL {
        return enabled_protocols.contains(&protocol.to_ascii_lowercase());
    }
    let mut buffer = [0u8; MAX_STACK_PROTOCOL];
    let lowered = &mut buffer[..protocol.len()];
    lowered.copy_from_slice(protocol.as_bytes());
    lowered.make_ascii_lowercase();
    std::str::from_utf8(lowered).is_ok_and(|lowered| enabled_protocols.contains(lowered))
}

fn protocol_char(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || matches!(byte, b'+' | b'-' | b'.')
}

fn plain_link_has_valid_left_boundary(content: &str, offset: usize) -> bool {
    let Some(previous) = content[..offset].chars().next_back() else {
        return true;
    };

    !matches!(previous, '\'' | '$' | '%') && !previous.is_alphanumeric()
}

fn plain_link_candidate_end(slice: &str, colon: usize) -> usize {
    let mut cursor = colon + 1;

    while cursor < slice.len() {
        let ch = slice[cursor..]
            .chars()
            .next()
            .expect("cursor should remain on a char boundary");

        if ch.is_whitespace() || matches!(ch, '"' | '\'') {
            break;
        }

        if let Some(group_end) = balanced_plain_link_group_end(&slice[cursor..]) {
            cursor += group_end;
            continue;
        }

        if is_plain_link_group_opener(ch) || is_plain_link_group_closer(ch) {
            break;
        }

        cursor += ch.len_utf8();
    }

    cursor
}

fn balanced_plain_link_group_end(slice: &str) -> Option<usize> {
    let opener = slice.chars().next()?;
    let mut expected_closers = vec![plain_link_group_closer(opener)?];

    for (index, ch) in slice.char_indices().skip(1) {
        if ch.is_whitespace() || matches!(ch, '"' | '\'') {
            return None;
        }

        if let Some(expected) = plain_link_group_closer(ch) {
            expected_closers.push(expected);
            continue;
        }

        if Some(&ch) == expected_closers.last() {
            expected_closers.pop();
            if expected_closers.is_empty() {
                return Some(index + ch.len_utf8());
            }
            continue;
        }

        if is_plain_link_group_closer(ch) {
            return None;
        }
    }

    None
}

fn plain_link_group_closer(ch: char) -> Option<char> {
    match ch {
        '(' => Some(')'),
        '[' => Some(']'),
        '<' => Some('>'),
        _ => None,
    }
}

fn is_plain_link_group_opener(ch: char) -> bool {
    plain_link_group_closer(ch).is_some()
}

fn is_plain_link_group_closer(ch: char) -> bool {
    matches!(ch, ')' | ']' | '>')
}

fn trim_plain_link_end(candidate: &str) -> usize {
    let mut end = candidate.len();

    while end > 0 {
        let ch = candidate[..end]
            .chars()
            .next_back()
            .expect("candidate should be non-empty while trimming");
        if matches!(ch, ')' | ']' | '}') && ends_with_balanced_plain_link_group(&candidate[..end]) {
            break;
        }
        if matches!(ch, '.' | ',' | ';' | ':' | '!' | '?' | ')' | ']' | '}') {
            end -= ch.len_utf8();
            continue;
        }
        break;
    }

    end
}

fn ends_with_balanced_plain_link_group(candidate: &str) -> bool {
    candidate.char_indices().any(|(index, ch)| {
        is_plain_link_group_opener(ch)
            && balanced_plain_link_group_end(&candidate[index..])
                .is_some_and(|group_end| index + group_end == candidate.len())
    })
}

fn line_end_offset(content: &str, offset: usize) -> usize {
    content[offset..]
        .find('\n')
        .map(|relative| offset + relative)
        .unwrap_or(content.len())
}

/// Monotonic cursor over ignored ranges: offsets passed to `end_at` must not
/// decrease, which lets the scan loop skip ranges once instead of rescanning.
struct IgnoredRanges {
    ranges: Vec<Range<usize>>,
    next: usize,
}

impl IgnoredRanges {
    fn new(mut ranges: Vec<Range<usize>>) -> Self {
        ranges.sort_by_key(|range| (range.start, range.end));
        Self { ranges, next: 0 }
    }

    fn end_at(&mut self, offset: usize) -> Option<usize> {
        while self
            .ranges
            .get(self.next)
            .is_some_and(|range| range.end <= offset)
        {
            self.next += 1;
        }
        self.ranges
            .get(self.next)
            .filter(|range| range.start <= offset)
            .map(|range| range.end)
    }
}

fn newline_count(bytes: &[u8]) -> usize {
    bytes.iter().filter(|byte| **byte == b'\n').count()
}

#[cfg(test)]
mod tests {
    use super::{scan_links, LinkScanContext, LinkScanner, LinkScannerConfig};

    #[test]
    fn scans_basic_bracket_angle_and_plain_links_in_priority_order() {
        let content = "[[file:notes.org]] <https://example.com/a path> https://example.com";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 3);
        assert_eq!(links[0].format, "bracket");
        assert_eq!(links[0].raw, "[[file:notes.org]]");
        assert_eq!(links[0].raw_target, "file:notes.org");
        assert_eq!(links[0].link_type, "file");
        assert_eq!(links[0].path, "notes.org");
        assert_eq!(links[0].line, 1);

        assert_eq!(links[1].format, "angle");
        assert_eq!(links[1].raw, "<https://example.com/a path>");
        assert_eq!(links[1].raw_target, "https://example.com/a path");
        assert_eq!(links[1].link_type, "https");
        assert_eq!(links[1].path, "//example.com/a path");
        assert_eq!(links[1].search_option, None);

        assert_eq!(links[2].format, "plain");
        assert_eq!(links[2].raw, "https://example.com");
        assert_eq!(links[2].raw_target, "https://example.com");
        assert_eq!(links[2].link_type, "https");
        assert_eq!(links[2].path, "//example.com");
    }

    #[test]
    fn failed_bracket_and_angle_candidates_advance_safely() {
        let content = "[[broken\nhttps://example.com\n<broken\n<mailto:person@example.com>";

        let links = LinkScanner::new().scan(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 2);
        assert_eq!(links[0].format, "plain");
        assert_eq!(links[0].raw, "https://example.com");
        assert_eq!(links[0].line, 2);
        assert_eq!(links[1].format, "angle");
        assert_eq!(links[1].raw, "<mailto:person@example.com>");
        assert_eq!(links[1].line, 4);
    }

    #[test]
    fn angle_links_support_spaces_and_file_like_search_options() {
        let content = "\
<https://example.com/some path with spaces>
<file:~/code/main.c::255>
<file:~/xx.org::*My Target>
<file:~/xx.org::#my-custom-id>
<file:~/xx.org::/regexp/>
<file:::find me>
<file+sys:~/sys/path::7>
<file+emacs:~/emacs/path::*Target>";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let angle_links = links
            .into_iter()
            .filter(|link| link.format == "angle")
            .collect::<Vec<_>>();

        assert_eq!(
            angle_links
                .iter()
                .map(|link| {
                    (
                        link.raw.clone(),
                        link.raw_target.clone(),
                        link.link_type.clone(),
                        link.path.clone(),
                        link.search_option.clone(),
                    )
                })
                .collect::<Vec<_>>(),
            vec![
                (
                    "<https://example.com/some path with spaces>".to_string(),
                    "https://example.com/some path with spaces".to_string(),
                    "https".to_string(),
                    "//example.com/some path with spaces".to_string(),
                    None,
                ),
                (
                    "<file:~/code/main.c::255>".to_string(),
                    "file:~/code/main.c::255".to_string(),
                    "file".to_string(),
                    "~/code/main.c".to_string(),
                    Some("255".to_string()),
                ),
                (
                    "<file:~/xx.org::*My Target>".to_string(),
                    "file:~/xx.org::*My Target".to_string(),
                    "file".to_string(),
                    "~/xx.org".to_string(),
                    Some("*My Target".to_string()),
                ),
                (
                    "<file:~/xx.org::#my-custom-id>".to_string(),
                    "file:~/xx.org::#my-custom-id".to_string(),
                    "file".to_string(),
                    "~/xx.org".to_string(),
                    Some("#my-custom-id".to_string()),
                ),
                (
                    "<file:~/xx.org::/regexp/>".to_string(),
                    "file:~/xx.org::/regexp/".to_string(),
                    "file".to_string(),
                    "~/xx.org".to_string(),
                    Some("/regexp/".to_string()),
                ),
                (
                    "<file:::find me>".to_string(),
                    "file:::find me".to_string(),
                    "file".to_string(),
                    "".to_string(),
                    Some("find me".to_string()),
                ),
                (
                    "<file+sys:~/sys/path::7>".to_string(),
                    "file+sys:~/sys/path::7".to_string(),
                    "file+sys".to_string(),
                    "~/sys/path".to_string(),
                    Some("7".to_string()),
                ),
                (
                    "<file+emacs:~/emacs/path::*Target>".to_string(),
                    "file+emacs:~/emacs/path::*Target".to_string(),
                    "file+emacs".to_string(),
                    "~/emacs/path".to_string(),
                    Some("*Target".to_string()),
                ),
            ]
        );
    }

    #[test]
    fn angle_links_preserve_unknown_and_action_like_types_without_splitting() {
        let content = "<unknown:foo> <jira:ABC-123> <shell:ls *.org>";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let angle_links = links
            .into_iter()
            .filter(|link| link.format == "angle")
            .collect::<Vec<_>>();

        assert_eq!(angle_links.len(), 3);
        assert_eq!(angle_links[0].link_type, "unknown");
        assert_eq!(angle_links[0].path, "foo");
        assert_eq!(angle_links[0].search_option, None);
        assert_eq!(angle_links[1].link_type, "jira");
        assert_eq!(angle_links[1].path, "ABC-123");
        assert_eq!(angle_links[1].search_option, None);
        assert_eq!(angle_links[2].link_type, "shell");
        assert_eq!(angle_links[2].path, "ls *.org");
        assert_eq!(angle_links[2].search_option, None);
    }

    #[test]
    fn angle_candidates_ignore_unterminated_and_multiline_cases_and_recover() {
        let content = "<https://example.com\n<broken\n<https://example.org/ok>";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let angle_links = links
            .into_iter()
            .filter(|link| link.format == "angle")
            .collect::<Vec<_>>();

        assert_eq!(angle_links.len(), 1);
        assert_eq!(angle_links[0].raw, "<https://example.org/ok>");
        assert_eq!(angle_links[0].line, 3);
    }

    #[test]
    fn unicode_before_link_preserves_byte_offsets() {
        let content = "ä\nhttps://example.org";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].byte_start, "ä\n".len());
        assert_eq!(links[0].byte_end, content.len());
        assert_eq!(links[0].line, 2);
    }

    #[test]
    fn plain_link_detection_uses_configured_protocols() {
        let content = "jira:ABC-123 https://example.org";
        let config = LinkScannerConfig {
            plain_link_protocols: vec!["jira".to_string()],
        };

        let links = scan_links(content, &config, &LinkScanContext::default());

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].format, "plain");
        assert_eq!(links[0].raw, "jira:ABC-123");
        assert_eq!(links[0].link_type, "jira");
        assert_eq!(links[0].path, "ABC-123");
    }

    #[test]
    fn plain_link_detection_uses_expanded_default_protocols_and_excludes_actions() {
        let content = "\
attachment:projects.org doi:10.1000/182 irc:/irc.com/#emacs/bob bbdb:R.*Stallman shell:ls elisp:org-todo";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(
            links
                .iter()
                .map(|link| (link.raw.clone(), link.link_type.clone(), link.path.clone()))
                .collect::<Vec<_>>(),
            vec![
                (
                    "attachment:projects.org".to_string(),
                    "attachment".to_string(),
                    "projects.org".to_string(),
                ),
                (
                    "doi:10.1000/182".to_string(),
                    "doi".to_string(),
                    "10.1000/182".to_string(),
                ),
                (
                    "irc:/irc.com/#emacs/bob".to_string(),
                    "irc".to_string(),
                    "/irc.com/#emacs/bob".to_string(),
                ),
                (
                    "bbdb:R.*Stallman".to_string(),
                    "bbdb".to_string(),
                    "R.*Stallman".to_string(),
                ),
            ]
        );
    }

    #[test]
    fn plain_link_detection_accepts_explicit_action_protocols_case_insensitively() {
        let content = "shell:ls elisp:org-todo";
        let config = LinkScannerConfig {
            plain_link_protocols: vec!["SHELL".to_string(), "ElIsP".to_string()],
        };

        let links = scan_links(content, &config, &LinkScanContext::default());

        assert_eq!(
            links
                .iter()
                .map(|link| (link.raw.clone(), link.link_type.clone(), link.path.clone()))
                .collect::<Vec<_>>(),
            vec![
                (
                    "shell:ls".to_string(),
                    "shell".to_string(),
                    "ls".to_string(),
                ),
                (
                    "elisp:org-todo".to_string(),
                    "elisp".to_string(),
                    "org-todo".to_string(),
                ),
            ]
        );
    }

    #[test]
    fn plain_file_links_split_search_options_only_for_file_like_types() {
        let content = "\
file:~/code/main.c::255 file+sys:~/sys/path::*Target file+emacs:~/emacs/path::#custom-id file:::find attachment:projects.org::10 id:abc123::10 docview:paper.pdf::12 jira:file.org::10";
        let config = LinkScannerConfig {
            plain_link_protocols: vec![
                "file".to_string(),
                "file+sys".to_string(),
                "file+emacs".to_string(),
                "attachment".to_string(),
                "id".to_string(),
                "docview".to_string(),
                "jira".to_string(),
            ],
        };

        let links = scan_links(content, &config, &LinkScanContext::default());

        assert_eq!(
            links
                .iter()
                .map(|link| {
                    (
                        link.raw.clone(),
                        link.link_type.clone(),
                        link.path.clone(),
                        link.search_option.clone(),
                    )
                })
                .collect::<Vec<_>>(),
            vec![
                (
                    "file:~/code/main.c::255".to_string(),
                    "file".to_string(),
                    "~/code/main.c".to_string(),
                    Some("255".to_string()),
                ),
                (
                    "file+sys:~/sys/path::*Target".to_string(),
                    "file+sys".to_string(),
                    "~/sys/path".to_string(),
                    Some("*Target".to_string()),
                ),
                (
                    "file+emacs:~/emacs/path::#custom-id".to_string(),
                    "file+emacs".to_string(),
                    "~/emacs/path".to_string(),
                    Some("#custom-id".to_string()),
                ),
                (
                    "file:::find".to_string(),
                    "file".to_string(),
                    "".to_string(),
                    Some("find".to_string()),
                ),
                (
                    "attachment:projects.org::10".to_string(),
                    "attachment".to_string(),
                    "projects.org::10".to_string(),
                    None,
                ),
                (
                    "id:abc123::10".to_string(),
                    "id".to_string(),
                    "abc123::10".to_string(),
                    None,
                ),
                (
                    "docview:paper.pdf::12".to_string(),
                    "docview".to_string(),
                    "paper.pdf::12".to_string(),
                    None,
                ),
                (
                    "jira:file.org::10".to_string(),
                    "jira".to_string(),
                    "file.org::10".to_string(),
                    None,
                ),
            ]
        );
    }

    #[test]
    fn ignores_links_inside_configured_ignored_ranges() {
        let content = "https://example.org [[file:kept.org]]";
        let ignored_end = "https://example.org".len();
        let context = LinkScanContext {
            ignored_byte_ranges: std::iter::once(0..ignored_end).collect(),
        };

        let links = scan_links(content, &LinkScannerConfig::default(), &context);

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].format, "bracket");
        assert_eq!(links[0].raw, "[[file:kept.org]]");
    }

    #[test]
    fn bracket_links_preserve_basic_description_field() {
        let content = "[[https://example.org][Example]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].format, "bracket");
        assert_eq!(links[0].raw_target, "https://example.org");
        assert_eq!(links[0].raw_description.as_deref(), Some("Example"));
        assert_eq!(links[0].path, "//example.org");
        assert_eq!(links[0].search_option, None);
    }

    #[test]
    fn bracket_links_preserve_escaped_target_brackets() {
        let content = r"[[https://example.org/\[section\]][desc]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].raw_target, r"https://example.org/\[section\]");
        assert_eq!(links[0].logical_target, "https://example.org/[section]");
        assert_eq!(links[0].raw_description.as_deref(), Some("desc"));
        assert_eq!(
            &content[links[0].target_byte_start..links[0].target_byte_end],
            links[0].raw_target
        );
        assert_eq!(
            &content
                [links[0].description_byte_start.unwrap()..links[0].description_byte_end.unwrap()],
            "desc"
        );
    }

    #[test]
    fn invalid_unescaped_target_brackets_are_rejected() {
        let content = "[[bad[target]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert!(links.is_empty());
    }

    #[test]
    fn odd_and_even_backslashes_control_target_delimiters() {
        let content = "[[target\\]]] [[target\\\\]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let bracket_links = links
            .into_iter()
            .filter(|link| link.format == "bracket")
            .collect::<Vec<_>>();

        assert_eq!(bracket_links.len(), 2);
        assert_eq!(bracket_links[0].raw, "[[target\\]]]");
        assert_eq!(bracket_links[0].raw_target, r"target\]");
        assert_eq!(bracket_links[0].logical_target, "target]");
        assert_eq!(bracket_links[1].raw, "[[target\\\\]]");
        assert_eq!(bracket_links[1].raw_target, r"target\\");
        assert_eq!(bracket_links[1].logical_target, r"target\");
    }

    #[test]
    fn bracket_compatibility_cases_keep_source_ranges_and_recover_after_malformed_input() {
        let content = concat!(
            "[[https://www.gnu.org\\\\][Test]] tail\n",
            "[[https://www.gnu.org\\]\\[brackets need to be escaped \\[\\] in the path\\]][test]] tail\n",
            "[[https://www.gnu.org][[Test]]]] tail\n",
            "[[target][]]\n[[target]]"
        );
        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        assert_eq!(links.len(), 4);
        assert_eq!(links[0].raw_target, r"https://www.gnu.org\\");
        assert_eq!(links[0].logical_target, r"https://www.gnu.org\");
        assert_eq!(links[0].raw_description.as_deref(), Some("Test"));
        assert_eq!(
            links[1].logical_target,
            "https://www.gnu.org][brackets need to be escaped [] in the path]"
        );
        assert_eq!(links[1].raw_description.as_deref(), Some("test"));
        assert_eq!(links[2].raw_description.as_deref(), Some("[Test"));
        assert_eq!(links[3].raw, "[[target]]");
        for link in links {
            assert_eq!(&content[link.byte_start..link.byte_end], link.raw);
            assert_eq!(
                &content[link.target_byte_start..link.target_byte_end],
                link.raw_target
            );
            if let (Some(start), Some(end), Some(description)) = (
                link.description_byte_start,
                link.description_byte_end,
                link.raw_description.as_deref(),
            ) {
                assert_eq!(&content[start..end], description);
            }
        }
    }

    #[test]
    fn escaped_target_delimiter_does_not_hide_a_later_valid_link() {
        let content = concat!(
            r"[[https://www.gnu.org\][Test]]",
            "\n",
            r"[[https://valid.example][valid]]"
        );
        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let bracket_links = links
            .iter()
            .filter(|link| link.format == "bracket")
            .collect::<Vec<_>>();
        assert_eq!(bracket_links.len(), 1);
        let link = bracket_links[0];
        assert_eq!(link.raw, "[[https://valid.example][valid]]");
        assert_eq!(link.raw_target, "https://valid.example");
        assert_eq!(link.logical_target, "https://valid.example");
        assert_eq!(link.raw_description.as_deref(), Some("valid"));
        assert_eq!(&content[link.byte_start..link.byte_end], link.raw);
        assert_eq!(
            &content[link.target_byte_start..link.target_byte_end],
            link.raw_target
        );
        assert_eq!(
            &content[link.description_byte_start.unwrap()..link.description_byte_end.unwrap()],
            "valid"
        );
    }

    #[test]
    fn zero_width_space_between_brackets_does_not_close_candidate() {
        let content = "ä [[https://example.org][desc]\u{200B}]\n[[target]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let bracket_links = links
            .into_iter()
            .filter(|link| link.format == "bracket")
            .collect::<Vec<_>>();

        assert_eq!(bracket_links.len(), 1);
        assert_eq!(bracket_links[0].raw, "[[target]]");
        assert_eq!(
            bracket_links[0].byte_start,
            content.find("[[target]]").unwrap()
        );
    }

    #[test]
    fn multiline_bracket_candidates_are_ignored_without_crossing_newlines() {
        let content = "[[target][desc\n[[target]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let bracket_links = links
            .into_iter()
            .filter(|link| link.format == "bracket")
            .collect::<Vec<_>>();

        assert_eq!(bracket_links.len(), 1);
        assert_eq!(bracket_links[0].raw, "[[target]]");
        assert_eq!(bracket_links[0].line, 2);
    }

    #[test]
    fn invalid_bracket_candidate_does_not_block_later_valid_link() {
        let content = "[[bad[target]] [[target]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].raw, "[[target]]");
        assert_eq!(links[0].byte_start, content.rfind("[[target]]").unwrap());
    }

    #[test]
    fn unicode_before_and_inside_bracket_links_preserves_byte_positions() {
        let content = "ä [[https://example.org/ü][dësc]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        assert_eq!(links.len(), 1);
        assert_eq!(links[0].raw_target, "https://example.org/ü");
        assert_eq!(links[0].raw_description.as_deref(), Some("dësc"));
        assert_eq!(links[0].byte_start, "ä ".len());
        assert_eq!(links[0].byte_end, content.len());
    }

    /// Expected values come from Emacs 29.3 / Org 9.6.15 (`org-element` link `:type`, `:path`,
    /// `:search-option`): a dotted prefix is not a registered link type, so the target is fuzzy.
    #[test]
    fn dotted_prefix_is_not_a_link_type_unless_configured() {
        // (target, type, path, search option)
        let cases = [
            ("test.org::Heading", "fuzzy", "test.org::Heading", None),
            ("test.org::#1", "fuzzy", "test.org::#1", None),
            ("test.org::*Heading", "fuzzy", "test.org::*Heading", None),
            ("test.org", "fuzzy", "test.org", None),
            ("test.org:foo", "fuzzy", "test.org:foo", None),
            ("a.b:c::d", "fuzzy", "a.b:c::d", None),
            ("./test.org::Heading", "file", "./test.org", Some("Heading")),
            (
                "file:test.org::Heading",
                "file",
                "test.org",
                Some("Heading"),
            ),
            // Kept until the unregistered-scheme decision (#80).
            ("unknown:thing", "unknown", "thing", None),
        ];
        for (target, link_type, path, search_option) in cases {
            let links = scan_links(
                &format!("[[{target}]]"),
                &LinkScannerConfig::default(),
                &LinkScanContext::default(),
            );
            let link = &links[0];
            assert_eq!(
                (
                    link.link_type.as_str(),
                    link.path.as_str(),
                    link.search_option.as_deref()
                ),
                (link_type, path, search_option),
                "{target}"
            );
        }

        let configured = LinkScannerConfig {
            plain_link_protocols: vec!["a.b".to_string()],
        };
        let links = scan_links("[[a.b:c]]", &configured, &LinkScanContext::default());
        assert_eq!(
            (links[0].link_type.as_str(), links[0].path.as_str()),
            ("a.b", "c")
        );
    }

    #[test]
    fn bracket_links_classify_supported_targets_and_split_file_like_search_options() {
        let content = "\
[[file:notes.org::42]]
[[unknown:foo]]
[[shell:ls]]
[[target]]
[[./notes.org::10]]
[[../notes.org]]
[[~/notes.org]]
[[/tmp/notes.org]]
[[#custom-id]]
[[*Heading]]
[[dedicated target]]
[[notes.org]]";

        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );
        let bracket_links = links
            .into_iter()
            .filter(|link| link.format == "bracket")
            .collect::<Vec<_>>();

        assert_eq!(bracket_links.len(), 12);
        assert_eq!(
            bracket_links
                .iter()
                .map(|link| {
                    (
                        link.raw_target.clone(),
                        link.link_type.clone(),
                        link.path.clone(),
                        link.search_option.clone(),
                    )
                })
                .collect::<Vec<_>>(),
            vec![
                (
                    "file:notes.org::42".to_string(),
                    "file".to_string(),
                    "notes.org".to_string(),
                    Some("42".to_string()),
                ),
                (
                    "unknown:foo".to_string(),
                    "unknown".to_string(),
                    "foo".to_string(),
                    None,
                ),
                (
                    "shell:ls".to_string(),
                    "shell".to_string(),
                    "ls".to_string(),
                    None,
                ),
                (
                    "target".to_string(),
                    "fuzzy".to_string(),
                    "target".to_string(),
                    None,
                ),
                (
                    "./notes.org::10".to_string(),
                    "file".to_string(),
                    "./notes.org".to_string(),
                    Some("10".to_string()),
                ),
                (
                    "../notes.org".to_string(),
                    "file".to_string(),
                    "../notes.org".to_string(),
                    None,
                ),
                (
                    "~/notes.org".to_string(),
                    "file".to_string(),
                    "~/notes.org".to_string(),
                    None,
                ),
                (
                    "/tmp/notes.org".to_string(),
                    "file".to_string(),
                    "/tmp/notes.org".to_string(),
                    None,
                ),
                (
                    "#custom-id".to_string(),
                    "custom-id".to_string(),
                    "custom-id".to_string(),
                    None,
                ),
                (
                    "*Heading".to_string(),
                    "fuzzy".to_string(),
                    "*Heading".to_string(),
                    None,
                ),
                (
                    "dedicated target".to_string(),
                    "fuzzy".to_string(),
                    "dedicated target".to_string(),
                    None,
                ),
                (
                    "notes.org".to_string(),
                    "fuzzy".to_string(),
                    "notes.org".to_string(),
                    None,
                ),
            ]
        );
    }

    /// Each row is `(content, expected links)` with `(raw, target, description, source_after)`.
    /// The description closes at the first `]]` on the same line and the remaining source is
    /// left for later scanning.
    #[test]
    fn description_closes_at_first_delimiter_and_leaves_trailing_source() {
        type Expected = (&'static str, &'static str, &'static str, &'static str);
        let cases: &[(&str, &[Expected])] = &[
            (
                "[[https://example.org][desc with [brackets]]",
                &[(
                    "[[https://example.org][desc with [brackets]]",
                    "https://example.org",
                    "desc with [brackets",
                    "",
                )],
            ),
            (
                "[[https://example.org][text [[https://nested.example]] more]]",
                &[(
                    "[[https://example.org][text [[https://nested.example]]",
                    "https://example.org",
                    "text [[https://nested.example",
                    " more]]",
                )],
            ),
            (
                concat!(
                    r"[[https://orgmode.org][test [[https://test.com]]no more link",
                    "\n",
                    r"[[https://orgmode.org][test [[https://test.com]] me [again] oder nicht ]]"
                ),
                &[
                    (
                        "[[https://orgmode.org][test [[https://test.com]]",
                        "https://orgmode.org",
                        "test [[https://test.com",
                        "no more link",
                    ),
                    (
                        "[[https://orgmode.org][test [[https://test.com]]",
                        "https://orgmode.org",
                        "test [[https://test.com",
                        " me [again]",
                    ),
                ],
            ),
            (
                concat!(
                    "[[https://www.gnu.org][[[[[[Test]]]]\n",
                    "[[https://www.gnu.org][[][][]]]]\n",
                    "[[https://valid.example][valid]]"
                ),
                &[
                    (
                        "[[https://www.gnu.org][[[[[[Test]]",
                        "https://www.gnu.org",
                        "[[[[[Test",
                        "]]",
                    ),
                    (
                        "[[https://www.gnu.org][[][][]]",
                        "https://www.gnu.org",
                        "[][][",
                        "]]",
                    ),
                    (
                        "[[https://valid.example][valid]]",
                        "https://valid.example",
                        "valid",
                        "",
                    ),
                ],
            ),
        ];

        for (content, expected) in cases {
            let links = scan_links(
                content,
                &LinkScannerConfig::default(),
                &LinkScanContext::default(),
            );
            assert_eq!(links.len(), expected.len(), "link count for {content:?}");
            for (link, (raw, target, description, after)) in links.iter().zip(*expected) {
                assert_eq!(link.raw, *raw, "raw for {content:?}");
                assert_eq!(link.raw_target, *target);
                assert_eq!(link.logical_target, *target);
                assert_eq!(link.raw_description.as_deref(), Some(*description));
                assert_eq!(&content[link.byte_start..link.byte_end], *raw);
                assert_eq!(
                    &content[link.target_byte_start..link.target_byte_end],
                    *target
                );
                assert_eq!(
                    &content
                        [link.description_byte_start.unwrap()..link.description_byte_end.unwrap()],
                    *description
                );
                assert!(
                    content[link.byte_end..].starts_with(after),
                    "source after {raw:?} in {content:?}"
                );
            }
        }
    }

    /// Each row is `(content, expected raw)`; `None` means no plain link is detected. Rows cover
    /// the left boundary (Org `org-link-plain-re` prefix rules), trailing punctuation trimming
    /// and balanced suffixes. The reported byte range must slice back to the raw text.
    #[test]
    fn plain_link_boundaries_follow_reviewed_org_examples() {
        const URL: &str = "https://www.example.com";
        const PATH: &str = "https://example.org/path";
        let cases: &[(&str, Option<&str>)] = &[
            // Left boundary.
            ("!https://www.example.com", Some(URL)),
            ("\"https://www.example.com", Some(URL)),
            ("_https://www.example.com", Some(URL)),
            ("'https://www.example.com", None),
            ("$https://www.example.com", None),
            ("%https://www.example.com", None),
            ("xhttps://www.example.com", None),
            ("Prefix:https://www.example.com", Some(URL)),
            // Trailing punctuation and ends.
            (
                "See https://example.org/test.]",
                Some("https://example.org/test"),
            ),
            (
                "https://example.org/path with text after whitespace",
                Some(PATH),
            ),
            (
                "https://example.org/path<balanced-suffix>",
                Some("https://example.org/path<balanced-suffix>"),
            ),
            (
                "https://example.org/path(foo)",
                Some("https://example.org/path(foo)"),
            ),
            (
                "https://example.org/path[foo]",
                Some("https://example.org/path[foo]"),
            ),
            ("https://example.org/path.", Some(PATH)),
            ("https://example.org/path,", Some(PATH)),
            ("https://example.org/path;", Some(PATH)),
            ("https://example.org/path:", Some(PATH)),
            ("https://example.org/path!", Some(PATH)),
            ("https://example.org/path?", Some(PATH)),
            (
                "https://example.org/path/",
                Some("https://example.org/path/"),
            ),
            (
                "https://example.org/path-",
                Some("https://example.org/path-"),
            ),
            (
                "https://example.org/path>not-part-of-plain-link",
                Some(PATH),
            ),
            (
                "https://example.org/path<not-part-of-plain-link",
                Some(PATH),
            ),
        ];

        for (content, expected) in cases {
            let links = scan_links(
                content,
                &LinkScannerConfig::default(),
                &LinkScanContext::default(),
            );
            let raws = links
                .iter()
                .map(|link| link.raw.as_str())
                .collect::<Vec<_>>();
            assert_eq!(
                raws,
                expected.iter().copied().collect::<Vec<_>>(),
                "plain links for {content:?}"
            );
            for link in &links {
                assert_eq!(link.line, 1);
                assert_eq!(&content[link.byte_start..link.byte_end], link.raw);
            }
        }
    }

    /// Multi-line variant of the boundary rows: only lines 1, 2, 3 and 8 contain a plain link,
    /// and each reported range slices back to the URL on its own line.
    #[test]
    fn plain_link_boundaries_report_line_and_byte_range_in_multiline_input() {
        let content = "\
!https://www.example.com
\"https://www.example.com
_https://www.example.com
'https://www.example.com
$https://www.example.com
%https://www.example.com
xhttps://www.example.com
Prefix:https://www.example.com";
        let links = scan_links(
            content,
            &LinkScannerConfig::default(),
            &LinkScanContext::default(),
        );

        let found = links
            .iter()
            .map(|link| (link.line, link.byte_start, link.byte_end))
            .collect::<Vec<_>>();
        let expected = [1_usize, 2, 3, 8]
            .map(|line| {
                let line_start = content
                    .split_inclusive('\n')
                    .take(line - 1)
                    .map(str::len)
                    .sum::<usize>();
                let url_start = line_start + content[line_start..].find("https://").unwrap();
                (
                    line as _,
                    url_start,
                    url_start + "https://www.example.com".len(),
                )
            })
            .to_vec();
        assert_eq!(found, expected);
        for link in &links {
            assert_eq!(
                &content[link.byte_start..link.byte_end],
                "https://www.example.com"
            );
        }
    }
}
