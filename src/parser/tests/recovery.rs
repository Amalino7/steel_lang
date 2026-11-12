//! Error recovery (`parser/recovery.rs`), missing `;` handling and lexer errors.

use super::helpers::*;

#[test]
fn test_missing_semicolon_before_a_new_line_points_after_the_previous_token() {
    assert_parse_errors("let a = 1\nlet b = 2;", &[("E1010", "1:10")]);
}

#[test]
fn test_missing_semicolon_on_the_same_line_is_reported_once() {
    assert_parse_errors("let a = 1 2; let b = 3;", &[("E1010", "1:11")]);
}

#[test]
fn test_function_body_has_no_tail_expression() {
    assert_parse_errors("func f(): number { 1 }", &[("E1010", "1:22")]);
}

#[test]
fn test_block_expression_tail() {
    assert_parses_ok("let x = { let a = 1; a };");
    assert_parses_ok("let x = { if a { f(); } g() };");
}

#[test]
fn test_brace_statement_has_no_continuation() {
    // `{ … }` at statement start is a whole statement, so `+ 1` starts a new (invalid) one.
    assert_parse_errors("func f() { { 1 } + 1; }", &[("E1010", "1:18")]);
}

#[test]
fn test_recovery_restarts_at_a_line_start_if() {
    let source = "func f() {\n let x = 1 * * 2\n if c { g(); }\n h(;\n}";
    // `if` is parsed: the only other error is the one inside `h(`.
    assert_parse_errors(source, &[("E1010", "2:14"), ("E1012", "4:4")]);
}

#[test]
fn test_recovery_skips_a_mid_line_if() {
    assert_error_count("func f() { let x = 1 * * if c { 1 } else { 2 }; g(); }", 1);
}

#[test]
fn test_recovery_stops_at_declarations_after_a_broken_one() {
    assert_error_count("let a = ; public struct S {} extern func g(); let b = ;", 2);
}

#[test]
fn test_stray_closers_at_top_level_do_not_hang() {
    // Unmatched closers have no enclosing construct at top level: recovery steps over them.
    assert_error_count(") ] }", 1);
    assert_error_count("let a = 1; ) let b = 2;", 1);
}

#[test]
fn test_stray_closer_in_block_does_not_hang() {
    assert_error_count("func f() { ) let a = 1; }", 1);
}

#[test]
fn test_one_bad_method_does_not_abort_the_impl() {
    let source =
        "impl P {\n func a(self) { 1 + ; }\n func b(self x) {}\n func c(self) {}\n}\nlet y = 1;";
    // `self x`: a missing `,`, then `x` without a type. Method `c` and the `let` still parse.
    assert_parse_errors(
        source,
        &[("E1010", "2:21"), ("E1013", "3:13"), ("E1010", "3:15")],
    );
}

#[test]
fn test_bad_item_in_impl_body_recovers_to_the_next_method() {
    let source = "impl P {\n let x = 1;\n func b(self) {}\n}";
    assert_error_count(source, 1);
}

#[test]
fn test_bad_match_arm_is_skipped() {
    assert_error_count("let x = match y { .A => , .B => 2 };", 1);
    assert_error_count("let x = match y { 5 => 1, .B => 2 };", 1);
}

#[test]
fn test_error_inside_interpolation_recovers() {
    // Reported at the `}`: the `b"` after it is the rest of the string, not an operand of `+`.
    assert_parse_errors("let s = \"a${ 1 + }b\"; let y = 2;", &[("E1010", "1:18")]);
    // Still at the `}` when the rest of the string spans lines.
    assert_parse_errors(
        "let s = \"a${ 1 + }b\nc\"; let y = 2;",
        &[("E1010", "1:18")],
    );
}

#[test]
fn test_restart_tokens_inside_interpolation_do_not_stop_the_skip() {
    // `let` and `;` restart statements, but the string goes on up to its `}`.
    assert_parse_errors("let s = \"a${ x let }b\"; let y = 2;", &[("E1014", "1:16")]);
    assert_parse_errors("let s = \"a${ x ; y }b\"; let y = 2;", &[("E1014", "1:16")]);
}

#[test]
fn test_string_piece_after_interpolation_is_not_an_operand() {
    assert_parse_errors("let s = \"${10 +} \"; let y = 2;", &[("E1010", "1:16")]);
    // Not `-"b${1}c"`: the piece after `}` can't start a new string.
    assert_parse_errors("let s = \"a${-}b${1}c\"; let y = 2;", &[("E1010", "1:14")]);
}

#[test]
fn test_empty_interpolation() {
    assert_parse_errors("let s = \"${}\"; let y = 2;", &[("E1032", "1:10")]);
}

#[test]
fn test_junk_before_interpolation_end_is_skipped() {
    assert_parse_errors("let s = \"a${ 1 ) }b\"; let y = 2;", &[("E1014", "1:16")]);
    assert_parse_errors("let s = \"a${ x y z }b\"; let y = 2;", &[("E1014", "1:16")]);
    assert_error_contains("let s = \"a${ x y }b\";", "expected `}` to close `${`");
}

#[test]
fn test_interpolation_never_closed_is_an_unterminated_string() {
    assert_parse_errors("let s = \"a${ 1 + 2\nlet y = 2;", &[("E1001", "1:9")]);
    // A missing `}` before the `"`: the `"` opens a nested string, so the outer one never ends. Reported once,
    // from the outer `"`, even when later quotes pair up with the nested ones.
    assert_parse_errors("let s = \"${10 + 10\";\nlet y = 2;", &[("E1001", "1:9")]);
    assert_parse_errors(
        "let s = \"${a + b\";\nlet t = 1;\nprintln(\"done\");\n",
        &[("E1001", "1:9")],
    );
    // Something inside the interpolation that runs into the end reports it instead.
    assert_parse_errors("let s = \"${ \"\"\"raw", &[("E1001", "1:13")]);
}

#[test]
fn test_block_inside_an_interpolation_running_to_eof_terminates() {
    assert_parse_errors("let s = \"${ { 1 +", &[("E1001", "1:9")]);
    assert_parse_errors("let s = \"${ match x {", &[("E1001", "1:9")]);
    assert_parse_errors("let s = \"${ { let a = 1;", &[("E1001", "1:9")]);
}

#[test]
fn test_valid_interpolations_still_parse() {
    assert_parses_ok("let s = \"a${x}b${ { x + 1 } }c\";");
    assert_parses_ok("let s = \"${\"in${x}ner\"} ${m[\"k\"]} \\${lit}\";");
    assert_parses_ok("let s = \"multi\nline ${x}\nend\";");
    assert_parses_ok("let s = \"${\n  x * 2\n}\";");
    // A string inside an interpolation may span lines like any other.
    assert_parses_ok("let s = \"${\"a\nb\"} ${\"c\n${x}d\"}\";");
}

#[test]
fn test_lexer_symbol_is_dropped() {
    assert_parse_errors("let a = 1 @;", &[("E1000", "1:11")]);
}

#[test]
fn test_unterminated_raw_string_is_reported_as_raw() {
    assert_error_contains("let s = \"\"\"abc", "unterminated raw string");
    assert_error_count("let s = \"\"\"abc", 1);
    assert_error_contains("let s = \"${ \"\"\"raw", "unterminated raw string");
}

#[test]
fn test_unterminated_string_suppresses_later_errors() {
    assert_error_count(r#"let a = (1; let b = "abc"#, 2);
    assert_error_contains(r#"let b = "abc"#, "unterminated string");
    assert_error_count(r#"let b = "abc"#, 1);
}

#[test]
fn test_keyword_as_name_is_reported_as_such() {
    assert_error_contains("let match = 1;", "is a keyword");
    assert_error_contains("func while() {}", "is a keyword");
}

#[test]
fn test_bad_impl_interface_is_reported_once_and_the_body_still_parses() {
    // The `+;` error inside the body proves the methods were parsed.
    assert_parse_errors(
        "impl Foo: 123 { func a() { let x = 1 +; } }",
        &[("E1010", "1:11"), ("E1010", "1:39")],
    );
}

#[test]
fn test_missing_impl_interface_still_parses_the_body() {
    assert_parse_errors(
        "impl Foo: { func a() { let x = ; } }",
        &[("E1010", "1:11"), ("E1010", "1:32")],
    );
}

#[test]
fn test_wrong_closer_in_a_block_is_reported_once() {
    // The `]` belongs to no open construct, so the call's recovery skips it; the block never sees it.
    assert_parse_errors("func f() { let x = g(a, b]; }", &[("E1012", "1:26")]);
}

#[test]
fn test_block_closed_by_an_enclosing_paren_leaves_it_to_the_call() {
    // The block stops at the `)` its enclosing call awaits; the function keeps its own `}` and the next
    // statement's error is still reported.
    assert_parse_errors(
        "func f() {\n g({ let a = 1; );\n let b = 1 +;\n}",
        &[("E1012", "2:17"), ("E1010", "3:13")],
    );
}

#[test]
fn test_stray_closer_inside_a_list_is_skipped() {
    assert_parse_errors(
        "func f() { g(a b ] c); let y = 1 +; }",
        &[("E1013", "1:15"), ("E1012", "1:18"), ("E1010", "1:35")],
    );
}

#[test]
fn test_stray_closer_ends_no_statement() {
    // A `}` nothing awaits is junk, not the end of the statement: one error, at the `}`.
    assert_parse_errors(
        "let x = 1 }\nlet y = 2 +;",
        &[("E1010", "1:11"), ("E1010", "2:12")],
    );
}

#[test]
fn test_stray_paren_inside_an_interpolation_is_skipped() {
    // The call outside the string awaits a `)`, but nothing inside `${…}` can close it.
    assert_parse_errors(
        "func f() { g(\"v: ${ a ) }\"); let y = 1 +; }",
        &[("E1014", "1:23"), ("E1010", "1:41")],
    );
}

#[test]
fn test_errors_at_one_position_list_the_unclosed_delimiter_first() {
    use crate::parser::error::{Found, ParseError, ParseErrorKind, finalize};
    use crate::scanner::{FileId, Span, TokenType};
    let at = Span::new(5, 6, 1, FileId(0));
    let other = ParseError::new(ParseErrorKind::InvalidCharacter, at);
    let unclosed = ParseError::new(
        ParseErrorKind::UnclosedDelimiter {
            open: Span::new(0, 1, 1, FileId(0)),
            close: TokenType::RightParen,
            found: Found {
                kind: TokenType::RightBracket,
                span: at,
            },
        },
        at,
    );
    let errors = finalize(vec![other.clone(), unclosed.clone()], None);
    assert_eq!(errors, vec![unclosed, other]);
}

#[test]
fn test_skip_stops_at_an_awaited_closer_inside_an_unclosed_skipped_opener() {
    // The skipped `(` never closes and nothing before the `}` proves it. The block's `}` must stay the block's,
    // so `g` parses on its own and there is no "unclosed `{`" at the end of the file.
    let source = "func f() {\n let x = 1 2 (3\n}\nfunc g() {\n let z = 5 +;\n}";
    assert_parse_errors(source, &[("E1010", "2:12"), ("E1010", "5:13")]);
}

#[test]
fn test_statement_token_ends_an_unclosed_skipped_paren() {
    // `;` can't be inside `( )`, so it proves the skipped `(` unclosed: the skip ends there and the next
    // statement's error is reported.
    let source = "func f() {\n let x = 1 2 (3;\n let y = 4 +;\n}\nfunc g() {\n let z = 5 +;\n}";
    assert_parse_errors(
        source,
        &[("E1010", "2:12"), ("E1010", "3:13"), ("E1010", "6:13")],
    );
}

#[test]
fn test_statement_token_inside_a_skipped_brace_is_skipped() {
    // `let` is legal inside `{ }`, so the skipped block stays open and its `let` doesn't end the skip.
    assert_parse_errors(
        "func f() { let x = 1 2 { let a = (1; }; let y = 4 +; }",
        &[("E1010", "1:22"), ("E1010", "1:52")],
    );
}

#[test]
fn test_statement_token_inside_a_skipped_interpolation_is_skipped() {
    // The skip may not leave the string: `;` drops the `(` but the interpolation stays open.
    assert_parse_errors(
        "func f() { let x = 1 2 \"${ (a; }\"; let y = 1 +; }",
        &[("E1010", "1:22"), ("E1010", "1:47")],
    );
}

#[test]
fn test_skip_takes_a_mistyped_closer_as_the_skipped_openers() {
    // `[3)`: the `)` closes the skipped `[`, so the skip ends at the `;` and the next statement is reached.
    assert_parse_errors(
        "func f() { let x = 1 2 [3); let y = 4 +; }",
        &[("E1010", "1:22"), ("E1010", "1:40")],
    );
}

#[test]
fn test_skip_drops_an_unclosed_opener_inside_a_closed_one() {
    // `([3)`: the `)` closes the `(`, dropping the `[` opened inside it.
    assert_parse_errors(
        "func f() { let x = 1 2 ([3); let y = 4 +; }",
        &[("E1010", "1:22"), ("E1010", "1:41")],
    );
}

#[test]
fn test_skip_over_a_string_drops_an_unclosed_paren_inside_it() {
    assert_parse_errors(
        "func f() { let x = 1 2 \"${ (a }\"; let y = 1 +; }",
        &[("E1010", "1:22"), ("E1010", "1:46")],
    );
}

#[test]
fn test_skip_inside_an_interpolation_stops_at_its_end_past_an_unclosed_paren() {
    assert_parse_errors(
        "func f() { let s = \"${ a b ( }\"; let y = 1 +; }",
        &[("E1014", "1:26"), ("E1010", "1:45")],
    );
}

#[test]
fn test_skip_over_a_string_ignores_a_paren_inside_it_that_an_outer_call_awaits() {
    // The call awaits `)`, but the one inside `${…}` can't be it: the item's recovery passes the string and stops
    // at the `,`.
    assert_parse_errors(
        "func f() { g(1 + * \"${ a ) }\", 3); let y = 1 +; }",
        &[("E1010", "1:18"), ("E1010", "1:47")],
    );
}

#[test]
fn test_stray_closer_inside_a_skipped_block_is_junk() {
    // The `)` is not taken as the `{`'s closer: the skip stays inside the block to its `}`, as statement parsing
    // inside a block would.
    assert_parse_errors(
        "let x = 1 2 { a ) ; let y = 3 +; };\nlet z = 4 +;",
        &[("E1010", "1:11"), ("E1010", "2:12")],
    );
}

#[test]
fn test_missing_commas_between_match_arms_are_each_reported() {
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => 1\n        y => 2\n        z => 3 *,\n    }\n}",
        &[("E1010", "3:16"), ("E1010", "4:15"), ("E1010", "5:17")],
    );
    // On one line, a name after a value starts the next arm.
    assert_parse_errors(
        "func f() { match x { a => 1 b => 2 * } }",
        &[("E1010", "1:29"), ("E1010", "1:38")],
    );
}

#[test]
fn test_block_like_match_arm_bodies_need_no_comma() {
    assert_parses_ok(
        "func f() {\n    match x {\n        .A => if c { 1 } else { 2 }\n        .B => { 3 }\n        .C => match y { _ => 4 }\n        .D => 5\n    }\n}",
    );
}

#[test]
fn test_pattern_swallowed_by_the_previous_arm_is_reported_at_the_line_break() {
    // `1⏎.B` reads as a member access; the `=>` gives it away. The swallowed arm's body is still parsed.
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => 1\n        .B => 2 *,\n    }\n}",
        &[("E1015", "3:16"), ("E1010", "4:18")],
    );
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => g(1)\n        .B(v) => v *,\n    }\n}",
        &[("E1015", "3:19"), ("E1010", "4:21")],
    );
}

#[test]
fn test_pattern_swallowed_at_the_end_of_a_larger_expression() {
    // The `.B` ends up at the right edge of the value, however deep that is.
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => 1 + 2\n        .B => 3,\n    }\n}",
        &[("E1015", "3:20")],
    );
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => y = -z\n        .B => 3,\n    }\n}",
        &[("E1015", "3:21")],
    );
}

#[test]
fn test_arrow_without_a_pattern_is_not_a_swallowed_pattern() {
    // `a.b` is a real member access, so the pattern is what's missing: reported at the `=>`.
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => a.b\n        => 2,\n    }\n}",
        &[("E1010", "4:9")],
    );
    assert_error_contains(
        "func f() { match x { .A => { 1 } => 2 } }",
        "expected a pattern",
    );
}

#[test]
fn test_bad_match_arm_recovery_stops_at_the_next_line_pattern() {
    assert_parse_errors(
        "func f() {\n    match x {\n        .A => 1 +\n        .B => 2 *,\n    }\n}",
        &[("E1010", "4:9"), ("E1010", "4:18")],
    );
}

#[test]
fn test_statement_in_a_block_inside_a_match_arm_stays_the_blocks() {
    // A statement token ends the arms only directly in the `match`, not inside an arm's block.
    assert_parses_ok(
        "func f() { let v = match x { .A => { let a = 1; while a { g(); } a }, _ => 2 }; }",
    );
}

#[test]
fn test_semicolon_typed_for_a_comma_after_an_arm_is_one_error() {
    assert_parse_errors(
        "func f() {\n    let v = match x {\n        .A => 1;\n        .B => 2,\n    };\n}",
        &[("E1010", "3:16")],
    );
}

#[test]
fn test_match_unclosed_before_a_statement_leaves_it_to_the_block() {
    assert_parse_errors(
        "func f() {\n    let v = match x {\n        .A => 1 + ,\n    let y = 2 +;\n}",
        &[("E1010", "3:19"), ("E1012", "3:20"), ("E1010", "4:16")],
    );
    assert_parse_errors(
        "func f() {\n    let v = match x {\n        .A => 1,\n    let y = 2 +;\n}",
        &[("E1012", "3:17"), ("E1010", "4:16")],
    );
}

#[test]
fn test_statement_recovery_restarts_at_a_line_start_block() {
    assert_parse_errors(
        "func f() {\n    let x = 1 * * 2\n    {\n        let y = 2 +;\n    }\n}",
        &[("E1010", "2:17"), ("E1010", "4:20")],
    );
}

#[test]
fn test_top_level_only_declaration_ends_an_unclosed_impl_body() {
    assert_parse_errors(
        "impl Foo {\n    func a() {}\nstruct S { a: }",
        &[("E1012", "2:16"), ("E1010", "3:15")],
    );
}
