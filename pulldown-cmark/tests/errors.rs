use pulldown_cmark::{Options, Parser};

fn parse(md: &str) {
    let parser = Parser::new(md);

    for _ in parser {}
}

fn parse_all_options(md: &str) {
    let parser = Parser::new_ext(md, Options::all());

    for _ in parser {}
}

#[test]
fn test_lists_inside_code_spans() {
    parse(
        r"- `
x
**
  *
  `",
    );
}

#[test]
fn test_fuzzer_input_1() {
    parse(">\n >>><N\n");
}

#[test]
fn test_fuzzer_input_2() {
    parse(" \u{b}\\\r- ");
}

#[test]
fn test_fuzzer_input_3() {
    parse_all_options("\n # #\r\u{1c} ");
}

#[test]
fn test_fuzzer_input_4() {
    parse_all_options("\u{0}{\tϐ}\n-");
}

#[test]
fn test_fuzzer_input_5() {
    parse_all_options(" \u{c}{}\n-\n");
}

#[test]
fn test_fuzzer_input_6() {
    parse("*\t[][\n\t<p]>\n\t[]");
}

#[test]
fn test_fuzzer_input_7() {
    parse_all_options("[][{]}\n-");
}

#[test]
fn test_fuzzer_input_8() {
    parse_all_options("a\n \u{c}{}\n-");
}

#[test]
fn test_fuzzer_input_9() {
    parse_all_options("a\n \u{c}{}\\\n-");
}

#[test]
fn test_fuzzer_input_10() {
    parse_all_options("[[    \t\n   \u{c}\u{c}\u{c}\u{c}\u{c}    {}\n-\r\u{e}\u{0}\u{0}{# }\n\u{b}\u{b}\u{b}\u{b}\u{b}\u{b}\u{b}\u{b}\u{b}\u{b}\u{0}\u{0}");
}

#[test]
fn test_fuzzer_input_11() {
    parse_all_options(
        "[[\u{c}\u{c}   \t\n   \u{c}\u{c}\u{c}\u{c}\u{c}\u{c}\u{c}\u{c}\u{c}       {}\n-\r\u{e}",
    );
}

#[test]
fn test_fuzzer_input_12() {
    parse_all_options("\u{c}-\n\u{c}\n-");
}

#[test]
fn test_fuzzer_input_13() {
    // Does not fail with Options::all():
    Parser::new_ext(
        ".\r> ^](\r\u{c}\r\0\0\r.\r[^\0\0\\\0\0\0^^^^^]",
        Options::ENABLE_FOOTNOTES,
    );
}

#[test]
fn test_wrong_code_block() {
    parse(
        r##"```
 * ```
 "##,
    );
}

#[test]
fn test_unterminated_link() {
    parse("[](\\");
}

#[test]
fn test_unterminated_autolink() {
    parse("<a");
}

#[test]
fn test_infinite_loop() {
    parse("[<!W\n\\\n");
}

#[test]
fn test_html_tag() {
    parse("<script\u{feff}");
}

// all of test_bad_slice_* were found in https://github.com/raphlinus/pulldown-cmark/issues/521
#[test]
fn test_bad_slice_a() {
    parse("><a\n");
}

#[test]
fn test_bad_slice_b() {
    parse("><a a\n");
}

#[test]
fn test_bad_slice_unicode() {
    parse("><a a=\n毿>")
}

#[test]
fn test_simd_wrapping_shr_issue_651() {
    parse("`````````````````````````````````x`");
}

#[test]
fn issue_1112() {
    parse("<!S\r:");
}

#[test]
fn container_fence_at_end_of_input_ranges() {
    // An opening container fence on the last line, without a line ending: every event's range
    // must lie within the input (it used to end one byte past it).
    for md in [":::T", "1) :::r", "_\n::::_", ":::T  "] {
        let parser = Parser::new_ext(
            md,
            Options::ENABLE_CONTAINER_EXTENSIONS | Options::ENABLE_DEFINITION_LIST,
        );
        for (event, range) in parser.into_offset_iter() {
            assert!(range.end <= md.len(), "{event:?} range {range:?} in {md:?}");
            let _ = &md[range];
        }
    }
}

#[test]
fn issue_1200_tasklist_backslash_setext_heading() {
    let opts = Options::ENABLE_TASKLISTS | Options::ENABLE_HEADING_ATTRIBUTES;
    for md in [
        "- [ ] \\\n  ---\n",
        "- [x] \\\n  ---\n",
        "- [ ] \\\n  ===\n",
        "1. [ ] \\\n   ---\n",
        "- [ ] \\\n  ---",
    ] {
        let with_attrs: Vec<_> = Parser::new_ext(md, opts).into_offset_iter().collect();
        let without_attrs: Vec<_> = Parser::new_ext(md, Options::ENABLE_TASKLISTS)
            .into_offset_iter()
            .collect();
        assert_eq!(with_attrs, without_attrs, "mismatch for {md:?}");
    }
}
