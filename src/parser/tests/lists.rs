//! Comma lists (`parser/lists.rs`): trailing commas, missing separators, missing closers, and the validation
//! done on the parsed list.

use super::helpers::*;

#[test]
fn test_trailing_comma_is_allowed_in_every_list() {
    for source in [
        "let x = f(1, 2,);",
        "let x = (1, 2,);",
        "let x = [1, 2,];",
        "let x = [1: 2,];",
        "let x = |a, b,| a;",
        "func f(a: number,) {}",
        "let f: func(number,): number = g;",
        "func f<T,>() {}",
        "let x: List<number,> = y;",
        "let x: (number, string,) = y;",
        "struct P { x: number, }",
        "enum E { A(number,), B { x: number, }, }",
        "let (a, b,) = t;",
        "let P(x: a, y: b,) = t;",
        "match x { .V(a, b,) => 1 }",
        "impl P: A, B, {}",
        "import a/{b, c,};",
    ] {
        assert_parses_ok(source);
    }
}

#[test]
fn test_missing_separator_is_reported_and_both_items_kept() {
    assert_parse_errors("let x = f(1 2);", &[("E1013", "1:12")]);
    assert_parse_errors("struct P { x: number y: number }", &[("E1013", "1:21")]);
    assert_parse_errors("enum E { A B }", &[("E1013", "1:11")]);
    assert_parse_errors("let (a b) = t;", &[("E1013", "1:7")]);
}

#[test]
fn test_missing_separator_in_struct_keeps_both_fields() {
    // Only the separator error: both fields parsed, so nothing else (like a missing `}`) is reported.
    assert_error_count("struct P { x: number y: number } let z = 1;", 1);
}

#[test]
fn test_empty_item_between_commas_is_reported() {
    assert_parse_errors("let x = f(1,, 2);", &[("E1010", "1:13")]);
    assert_parse_errors("let x = f(,);", &[("E1010", "1:11")]);
}

#[test]
fn test_bad_item_is_skipped_to_the_next_comma() {
    // The error is on the bad argument; the rest of the call and the next statement still parse.
    assert_parse_errors("let x = f(1, 2 +, 3); let y = 2;", &[("E1010", "1:17")]);
}

#[test]
fn test_wrong_closer_is_reported_once() {
    // The `]` is reported as the missing item, and the `(` as unclosed where the statement ends.
    assert_parse_errors(
        "let x = f(1, ]; let y = 2;",
        &[("E1010", "1:14"), ("E1012", "1:15")],
    );
}

#[test]
fn test_list_stopped_mid_line_after_an_item_names_only_the_closer() {
    // A token that could start an item is already taken as a missing `,`, so whatever stops the list can't be
    // fixed by a `,`.
    assert_parse_errors("let x = f(1 => 2); let y = 3;", &[("E1012", "1:13")]);
    assert_error_contains(
        "let x = f(1 => 2); let y = 3;",
        "expected `)` to close `(`, found `=>`",
    );
}

#[test]
fn test_missing_closer_points_after_the_last_item_and_mentions_the_closer() {
    assert_parse_errors("let x = f(1, 2;", &[("E1012", "1:15")]);
    assert_error_contains("let x = f(1, 2;", "expected `)` to close `(`");
}

#[test]
fn test_unclosed_list_stops_at_the_statement_boundary() {
    // The `let` on the next line is not swallowed while looking for `)`.
    assert_error_count("let x = f(1, 2\nlet y = 3;", 1);
}

#[test]
fn test_unclosed_index_reports_once() {
    assert_error_count("let x = a[1; let y = 2;", 1);
}

#[test]
fn test_greater_equal_closes_generic_arguments() {
    assert_parses(
        "let x: List<number>= y;",
        "(let (bind x) (type List (type number)) y)",
    );
}

#[test]
fn test_grouping_and_tuples() {
    assert_expr("(a)", "(group a)");
    assert_expr("(a,)", "(tuple a)");
    assert_expr("(a, b,)", "(tuple a b)");
    assert_parse_errors("let x = ();", &[("E1023", "1:9")]);
}

#[test]
fn test_tuple_type_and_binding_need_two_items_or_a_trailing_comma() {
    assert_parses_ok("let x: (number,) = y;");
    assert_parse_errors("let x: (number) = y;", &[("E1024", "1:8")]);
    assert_parse_errors("let x: () = y;", &[("E1023", "1:8")]);
    assert_parses_ok("let (a,) = t;");
    assert_parse_errors("let (a) = t;", &[("E1024", "1:5")]);
}

#[test]
fn test_empty_payloads_are_errors() {
    assert_parse_errors("enum E { A() }", &[("E1023", "1:11")]);
    assert_parse_errors("match x { .V() => 1 }", &[("E1023", "1:13")]);
}

#[test]
fn test_map_and_list_items_must_not_mix() {
    assert_expr("[:]", "(map)");
    assert_parse_errors("let x = [1: 2, 3];", &[("E1031", "1:16")]);
    assert_parse_errors("let x = [1, 2: 3];", &[("E1031", "1:13")]);
}

#[test]
fn test_self_parameter_rules() {
    assert_parses_ok("impl P { func f(self, a: number) {} }");
    assert_parse_errors("func f(self) {}", &[("E1021", "1:8")]);
    assert_parse_errors(
        "impl P { func f(a: number, self) {} }",
        &[("E1022", "1:28")],
    );
    assert_parse_errors("impl P { func f(self, self) {} }", &[("E1022", "1:23")]);
    assert_parse_errors(
        "interface I { func f(a: number, self); }",
        &[("E1022", "1:33")],
    );
}

#[test]
fn test_bad_item_is_reported_by_its_own_parser() {
    assert_parse_errors("let x = f(1, *2);", &[("E1010", "1:14")]);
    assert_error_contains("let x = f(1, *2);", "expected an expression");
    assert_parse_errors("func f(match: number) {}", &[("E1011", "1:8")]);
    assert_error_contains("func f(match: number) {}", "is a keyword");
    assert_parse_errors("struct P { 1: number }", &[("E1010", "1:12")]);
    assert_error_contains("struct P { 1: number }", "expected a name");
}

#[test]
fn test_failed_item_skips_the_list_shape_checks() {
    // Only the bad item: no "empty payload" or "empty tuple" on top of it.
    assert_parse_errors("let x = match y { .A(1) => 2 };", &[("E1010", "1:22")]);
    assert_parse_errors("enum E { A(1) }", &[("E1010", "1:12")]);
    assert_parse_errors("let (1) = t;", &[("E1010", "1:6")]);
}

#[test]
fn test_statement_boundary_at_an_item_position_is_a_missing_closer() {
    // The `;` is the statement's, not a bad argument, so it is neither reported nor consumed by the list.
    assert_parse_errors("func f() {\n h(;\n}", &[("E1012", "2:4")]);
    assert_error_contains("func f() {\n h(;\n}", "expected `)` to close `(`");
    assert_parse_errors("let x = f(a,;", &[("E1012", "1:13")]);
    assert_parse_errors("let x = foo(", &[("E1012", "1:13")]);
    assert_error_contains("let x = foo(", "expected `)` to close `(`");
}

#[test]
fn test_unclosed_nested_generics_do_not_swallow_the_initializer() {
    let source = "let m: List<List<number> = []; let y = 1;";
    assert_parse_errors(source, &[("E1012", "1:26")]);
    assert_error_contains(source, "expected `>` to close `<`");
}

#[test]
fn test_list_cut_at_a_line_break_leaves_the_next_line_alone() {
    // `g(c +)` is taken as the next argument behind a missing `,` (as close a fix as a missing `)` and `;`), so
    // its own error is still reported, and the `(` is unclosed at the `;`.
    assert_parse_errors(
        "let x = f(a, b\ng(c +);",
        &[("E1013", "1:15"), ("E1010", "2:6"), ("E1012", "2:7")],
    );
}

#[test]
fn test_missing_comma_across_lines_keeps_both_items() {
    assert_parse_errors("let x = f(\n a\n b\n);", &[("E1013", "2:3")]);
    // On a single line so far, the next line still continues the list when it ends with the closer.
    assert_parse_errors("let x = f(a\nb);", &[("E1013", "1:12")]);
}

#[test]
fn test_bad_binding_in_a_pattern_names_its_real_context() {
    assert_error_contains(
        "let x = match y { .A(1) => 2 };",
        "expected a name after `(`",
    );
    assert_error_contains("let 1 = 2;", "expected a name after `let`");
}

#[test]
fn test_unclosed_multi_line_list_is_reported_at_the_line_break() {
    // `g(c)` is taken as the next argument behind a missing `,`; the list never closes, so the `(` is unclosed at
    // the `;`. The next statement still parses.
    assert_parse_errors(
        "let x = foo(\n    a,\n    b\ng(c);\nlet y = 1 +;",
        &[("E1013", "3:6"), ("E1012", "4:5"), ("E1010", "5:12")],
    );
}

#[test]
fn test_missing_comma_at_a_line_break_is_reported_once_the_list_closes() {
    assert_parse_errors(
        "let x = foo(a, b\n    c.d);\nlet y = 1 +;",
        &[("E1013", "1:17"), ("E1010", "3:12")],
    );
    assert_parse_errors(
        "let x = foo(a, b\n    c, d);\nlet y = 1 +;",
        &[("E1013", "1:17"), ("E1010", "3:12")],
    );
}

#[test]
fn test_block_after_an_argument_is_the_body_of_an_unclosed_condition() {
    // Not a block argument with its `,` missing: the `if` keeps its body and its `else`.
    assert_parse_errors(
        "func f() {\n    if foo(a, b {\n        g();\n    } else {\n        h();\n    }\n    let z = 1 +;\n}",
        &[("E1012", "2:17"), ("E1010", "7:16")],
    );
}

#[test]
fn test_statement_expression_after_an_argument_ends_the_list() {
    // A line-start `return` is the code after the list, not the next argument behind a missing `,`.
    assert_parse_errors(
        "func f() {\n    let x = foo(a, b\n    return x;\n}\nlet y = 1 +;",
        &[("E1012", "2:21"), ("E1010", "5:12")],
    );
    assert_error_count(
        "func f() { let x = (a + b match c { _ => 1 } let y = 1 +; }",
        3,
    );
}

#[test]
fn test_failed_argument_recovery_stops_at_the_condition_body() {
    // The bad argument is reported, then the `(` left unclosed at the `{`, which stays the `if`'s body.
    assert_parse_errors(
        "func f() {\n    if foo(a + * b {\n        g();\n    }\n    let z = 1 +;\n}",
        &[("E1010", "2:16"), ("E1012", "2:20"), ("E1010", "5:16")],
    );
}

#[test]
fn test_mistyped_closer_awaited_by_an_outer_block_closes_the_list() {
    // The `}` is mid-line on the `[`'s line, and the function's `{` is on an earlier line: it is a mistyped `]`,
    // and the function keeps its own `}`.
    assert_parse_errors(
        "func f() {\n    let a = [1, 3, };\n    g();\n}\nlet y = 1 +;",
        &[("E1012", "2:20"), ("E1010", "5:12")],
    );
}

#[test]
fn test_closer_of_a_block_opened_on_the_same_line_stays_the_blocks() {
    assert_parse_errors(
        "func f() {\n    let v = { foo(1, 2 };\n    let y = 1 +;\n}",
        &[("E1012", "2:24"), ("E1010", "3:16")],
    );
}

#[test]
fn test_failed_item_in_an_angle_or_pipe_list_stops_at_the_body() {
    // The body after the broken list is parsed, so its own error is found.
    // The bad item is reported, then the list left unclosed at the body's `{`.
    assert_parse_errors(
        "func f(): List<* {\n    let x = 1 +;\n}\nlet y = 2 +;",
        &[
            ("E1010", "1:16"),
            ("E1012", "1:18"),
            ("E1010", "2:16"),
            ("E1010", "4:12"),
        ],
    );
    assert_parse_errors(
        "let f = |a, * {\n    let x = 1 +;\n};\nlet y = 2 +;",
        &[
            ("E1010", "1:13"),
            ("E1012", "1:15"),
            ("E1010", "2:16"),
            ("E1010", "4:12"),
        ],
    );
}

#[test]
fn test_item_failing_on_a_statement_keyword_is_skipped_past_it() {
    // The keyword is the bad item, not the code after the list: the list still closes.
    assert_parse_errors("func f(match: number) {}", &[("E1011", "1:8")]);
    assert_parse_errors(
        "func f(): List<if> { let x = 1 +; }",
        &[("E1010", "1:16"), ("E1010", "1:33")],
    );
}

// Junk after a complete item: the list reports the missing closer and skips the junk itself, up to its closer or the
// token the parent awaits next. The second error in each source proves the parent went on parsing.

#[test]
fn test_junk_in_generic_params_leaves_the_declaration_to_parse() {
    assert_parse_errors(
        "struct S<A ** > { a: Int, b: }",
        &[("E1012", "1:12"), ("E1010", "1:30")],
    );
    assert_parse_errors(
        "impl Foo<A ** { func a() { 1 +; } }",
        &[("E1012", "1:12"), ("E1010", "1:31")],
    );
}

#[test]
fn test_unclosed_generic_params_stop_at_the_parameter_list() {
    assert_parse_errors(
        "func f<A ** (a: Int) { let x = 1 +; }",
        &[("E1012", "1:10"), ("E1010", "1:35")],
    );
}

#[test]
fn test_broken_let_binding_or_annotation_stops_at_the_equals() {
    assert_parse_errors(
        "let (a, b] = (1, 2 +);",
        &[("E1012", "1:10"), ("E1010", "1:21")],
    );
    assert_parse_errors(
        "let x: List<Int ** = 1 +;",
        &[("E1012", "1:17"), ("E1010", "1:25")],
    );
}

#[test]
fn test_skip_after_a_mistyped_closer_stops_at_a_line_start_statement() {
    // The skip used to run through the `if` block and lose the `h(;` error.
    assert_parse_errors(
        "let x = g(1 ]\nif x {\n    h(;\n}",
        &[("E1012", "1:13"), ("E1010", "1:14"), ("E1012", "3:7")],
    );
}

#[test]
fn test_an_enclosing_lists_comma_is_not_an_inner_lists_end() {
    assert_parse_errors(
        "func f() {\n    let a = f(g(, 1));\n}",
        &[("E1010", "2:17")],
    );
}

#[test]
fn test_a_block_inside_a_list_ignores_the_lists_comma() {
    assert_parse_errors(
        "func f() {\n    let a = f({ a, b });\n}",
        &[("E1010", "2:18")],
    );
}
