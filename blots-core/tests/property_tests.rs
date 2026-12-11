use blots_core::{
    ast::{Expr, SpannedExpr},
    ast_to_source::{expr_to_source, expr_to_source_with_scope},
    environment::Environment,
    expressions::{evaluate_ast, evaluate_statement, pairs_to_expr},
    fast_parser::{
        SpannedStatement, Statement, StatementRange, parse_program, parse_program_spanned,
    },
    formatter::format_expr,
    heap::Heap,
    intern::Symbol,
    list::List,
    parser::{Rule, get_pairs},
    text::Text,
    values::{Value, format_display_number},
};
use fastrand::Rng;
use indexmap::IndexMap;
use std::cell::RefCell;
use std::rc::Rc;

fn pest_program(source: &str) -> Option<Vec<SpannedStatement>> {
    let mut statements = Vec::new();

    for pair in get_pairs(source).ok()? {
        if pair.as_rule() == Rule::EOI {
            continue;
        }

        let inner = pair.into_inner().next()?;
        let span = inner.as_span();
        let (start_line, start_col) = span.start_pos().line_col();
        let (end_line, end_col) = span.end_pos().line_col();
        let range = StatementRange {
            start_line,
            start_col,
            end_line,
            end_col,
        };

        let statement = match inner.as_rule() {
            Rule::expression => Statement::Expression(pairs_to_expr(inner.into_inner()).ok()?),
            Rule::output_declaration => {
                let first = inner.clone().into_inner().next()?;
                let (name, assigns) = match first.as_rule() {
                    Rule::identifier => (first.as_str(), false),
                    Rule::assignment => (first.into_inner().next()?.as_str(), true),
                    rule => unreachable!("unexpected output rule: {rule:?}"),
                };
                Statement::Output {
                    name: Symbol::intern(name),
                    expr: pairs_to_expr(inner.into_inner()).ok()?,
                    assigns,
                }
            }
            Rule::comment => Statement::Comment,
            rule => unreachable!("unexpected statement rule: {rule:?}"),
        };

        statements.push(SpannedStatement { statement, range });
    }

    Some(statements)
}

fn pest_expr(source: &str) -> Option<SpannedExpr> {
    let mut pairs = get_pairs(source).ok()?;
    let stmt = pairs.next()?;
    if stmt.as_rule() == Rule::EOI {
        return None;
    }

    let inner = stmt.into_inner().next()?;
    if inner.as_rule() != Rule::expression {
        return None;
    }

    let rest = pairs.next()?;
    if rest.as_rule() != Rule::EOI {
        return None;
    }

    pairs_to_expr(inner.into_inner()).ok()
}

fn assert_fast_parser_matches_pest(source: &str) -> bool {
    let spanned = parse_program_spanned(source);
    let plain = parse_program(source);
    assert_eq!(
        spanned.is_some(),
        plain.is_some(),
        "parse_program_spanned and parse_program disagreed on acceptance for {source:?}"
    );

    let Some(got) = spanned else {
        return false;
    };

    let stripped: Vec<_> = got.iter().map(|stmt| stmt.statement.clone()).collect();
    assert_eq!(
        stripped,
        plain.unwrap(),
        "parse_program_spanned and parse_program produced different ASTs for {source:?}"
    );

    let expected = pest_program(source)
        .unwrap_or_else(|| panic!("fast_parser accepted input rejected by pest: {source:?}"));
    assert_eq!(
        format!("{got:#?}"),
        format!("{expected:#?}"),
        "fast_parser disagreed with pest for {source:?}"
    );

    true
}

fn pick<'a>(rng: &mut Rng, choices: &'a [&'a str]) -> &'a str {
    choices[rng.usize(..choices.len())]
}

fn ws(rng: &mut Rng) -> &'static str {
    pick(
        rng,
        &[
            "", " ", "\t", "  ", " \t ", "\u{00a0}", "\r", "\x0b", "\x0c",
        ],
    )
}

fn nl(rng: &mut Rng) -> &'static str {
    pick(
        rng,
        &[
            "\n",
            "\r\n",
            "\n\n",
            "\r\n\r\n",
            "//c\n",
            "// é🎉\r\n",
            "// a\rb\n",
            " // hi\n",
            "\t//\r\n",
            "\r",
        ],
    )
}

fn wsnl(rng: &mut Rng) -> &'static str {
    if rng.u8(..3) == 0 { nl(rng) } else { ws(rng) }
}

fn ident(rng: &mut Rng) -> &'static str {
    pick(
        rng,
        &[
            "a", "b", "x", "y", "_", "_1", "__", "foo", "if_", "iffy", "thenx", "else1", "truex",
            "false_", "null0", "and1", "or2", "not3", "do_", "return1", "output_", "via", "into",
            "where", "via_", "into1", "where2", "sum", "map", "if", "then", "else", "and", "or",
            "not", "do", "return", "output", "true", "false", "null", "e", "E", "b0", "x0",
        ],
    )
}

fn number(rng: &mut Rng) -> &'static str {
    pick(
        rng,
        &[
            "0",
            "1",
            "2",
            "42",
            "999999999999999",
            "1000000000000000",
            "9007199254740991",
            "9007199254740992",
            "9007199254740993",
            "999999999999999999999999999999",
            "1e308",
            "1e309",
            "1e-308",
            "1e-324",
            "1e-400",
            "0.0",
            "-0",
            "+0",
            "+1",
            "-1",
            "1.",
            "1.0",
            ".5",
            "0.5",
            "1.e3",
            "1.e+3",
            "1.e-3",
            "1e3",
            "1E+3",
            "1E-3",
            "1e",
            "1e+",
            "1e-",
            "1_000",
            "1__000",
            "1_+2",
            "1_-2",
            "1__+2",
            "1_0.5",
            "1_0.",
            "1.5_0",
            "1._5",
            "1_.5",
            "1e1_0",
            "1e_1",
            "1_",
            "0b0",
            "0b101",
            "0b1__0",
            "+0b10",
            "-0b10",
            "0B10",
            "0b",
            "0b2",
            "0b1_",
            "0x0",
            "0xFF",
            "0xdead_beef",
            "0x1__2",
            "+0x1",
            "-0x1",
            "0X1",
            "0x",
            "0xg",
            "0x1_",
            "00",
            "01",
            "0000000000000001",
            "00000000000000001",
            "00.5",
            "1.2.3",
            "+.5",
            "-.5",
            "1e00",
            "1.0e+0",
            "1.a",
            "1.e",
            "0.e0",
            "18446744073709551615",
            "18446744073709551616",
            "9223372036854775807",
            "9223372036854775808",
            "0xFFFFFFFFFFFFFFFF",
            "0x10000000000000000",
            "0x7FFFFFFFFFFFFC00",
            "0x7FFFFFFFFFFFFE00",
        ],
    )
}

fn string_lit(rng: &mut Rng) -> &'static str {
    pick(
        rng,
        &[
            "\"\"",
            "''",
            "\"a\"",
            "'b'",
            "\"é\"",
            "\"🎉\"",
            "\"a\nb\"",
            "\"a\r\nb\"",
            "\"a\rb\"",
            "\"//notcomment\"",
            "\"\\n\"",
            "\"'\"",
            "'\"'",
            "\"a\\\"b\"",
            "\"é\n🎉\"",
            "'ü\r\n'",
            "\"a\r\r\nb\"",
            "\"\0\"",
            "\"\u{2028}\"",
            "\"\u{feff}\"",
        ],
    )
}

fn gen_arg(rng: &mut Rng, out: &mut String) {
    match rng.u8(..5) {
        0 => out.push_str(ident(rng)),
        1 => {
            out.push_str(ident(rng));
            if rng.u8(..3) == 0 {
                out.push_str(wsnl(rng));
            }
            out.push('?');
        }
        2 => {
            out.push_str("...");
            if rng.u8(..3) == 0 {
                out.push_str(wsnl(rng));
            }
            out.push_str(ident(rng));
        }
        3 => {
            out.push_str("...");
            out.push_str(ident(rng));
            out.push('?');
        }
        _ => {
            out.push_str(ident(rng));
            out.push_str("??");
        }
    }
}

fn gen_program_expr(rng: &mut Rng, depth: usize, out: &mut String) {
    let prefixes = if depth > 0 { rng.usize(..4) } else { 0 };
    for _ in 0..prefixes {
        out.push_str(pick(rng, &["-", "!", "not ", "not\t", "not\n"]));
    }

    let kind = if depth == 0 {
        rng.u8(..6)
    } else {
        rng.u8(..14)
    };

    match kind {
        0 => out.push_str(ident(rng)),
        1 => out.push_str(number(rng)),
        2 => out.push_str(string_lit(rng)),
        3 => {
            out.push('#');
            out.push_str(ident(rng));
        }
        4 => out.push_str(pick(rng, &["true", "false", "null"])),
        5 => out.push_str("[]"),
        6 => {
            out.push('(');
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
            out.push_str(wsnl(rng));
            out.push(')');
        }
        7 => {
            out.push('[');
            let count = rng.usize(..4);
            for i in 0..count {
                out.push_str(wsnl(rng));
                if rng.u8(..4) == 0 {
                    out.push_str("...");
                    out.push_str(ws(rng));
                }
                gen_program_expr(rng, depth - 1, out);
                if rng.u8(..4) == 0 {
                    out.push_str(ws(rng));
                    out.push_str("// item");
                }
                if i + 1 < count || rng.u8(..2) == 0 {
                    if rng.u8(..4) == 0 {
                        out.push_str(nl(rng));
                    }
                    out.push(',');
                }
            }
            out.push_str(wsnl(rng));
            out.push(']');
        }
        8 => {
            out.push('{');
            let count = rng.usize(..4);
            for i in 0..count {
                out.push_str(wsnl(rng));
                match rng.u8(..5) {
                    0 => {
                        out.push_str(ident(rng));
                        out.push_str(ws(rng));
                        out.push(':');
                        out.push_str(wsnl(rng));
                        gen_program_expr(rng, depth - 1, out);
                    }
                    1 => {
                        out.push_str(string_lit(rng));
                        out.push_str(ws(rng));
                        out.push(':');
                        out.push_str(wsnl(rng));
                        gen_program_expr(rng, depth - 1, out);
                    }
                    2 => {
                        out.push('[');
                        out.push_str(wsnl(rng));
                        gen_program_expr(rng, depth - 1, out);
                        out.push_str(wsnl(rng));
                        out.push(']');
                        out.push_str(ws(rng));
                        out.push(':');
                        out.push_str(wsnl(rng));
                        gen_program_expr(rng, depth - 1, out);
                    }
                    3 => {
                        out.push_str("...");
                        out.push_str(ws(rng));
                        gen_program_expr(rng, depth - 1, out);
                    }
                    _ => out.push_str(ident(rng)),
                }
                if i + 1 < count || rng.u8(..2) == 0 {
                    out.push(',');
                }
            }
            out.push_str(wsnl(rng));
            out.push('}');
        }
        9 => {
            out.push_str(ident(rng));
            out.push_str(ws(rng));
            out.push('=');
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
        }
        10 => {
            if rng.bool() {
                gen_arg(rng, out);
            } else {
                out.push('(');
                let count = rng.usize(..4);
                for i in 0..count {
                    out.push_str(wsnl(rng));
                    gen_arg(rng, out);
                    out.push_str(ws(rng));
                    if i + 1 < count || rng.u8(..2) == 0 {
                        out.push(',');
                        if rng.bool() {
                            out.push_str(ws(rng));
                        }
                        if rng.bool() {
                            out.push_str(nl(rng));
                        }
                    }
                }
                out.push_str(wsnl(rng));
                out.push(')');
            }
            out.push_str(ws(rng));
            out.push_str("=>");
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
        }
        11 => {
            out.push_str("if");
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
            out.push_str(wsnl(rng));
            out.push_str("then");
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
            out.push_str(wsnl(rng));
            out.push_str("else");
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
        }
        12 => {
            out.push_str("do");
            out.push_str(wsnl(rng));
            out.push('{');
            let count = rng.usize(..4);
            for _ in 0..count {
                out.push_str(wsnl(rng));
                if rng.u8(..4) == 0 {
                    out.push_str("// c");
                } else {
                    gen_program_expr(rng, depth - 1, out);
                }
                if rng.bool() {
                    out.push_str(ws(rng));
                    out.push_str("// eol");
                }
                out.push_str(ws(rng));
                out.push_str(if rng.bool() { ";" } else { nl(rng) });
            }
            out.push_str(wsnl(rng));
            out.push_str("return");
            out.push_str(wsnl(rng));
            gen_program_expr(rng, depth - 1, out);
            if rng.u8(..3) == 0 {
                out.push_str(ws(rng));
                out.push_str("// ret");
            }
            out.push_str(wsnl(rng));
            out.push('}');
        }
        _ => out.push_str("{}"),
    }

    let postfixes = if depth > 0 { rng.usize(..3) } else { 0 };
    for _ in 0..postfixes {
        if rng.u8(..5) == 0 {
            out.push(' ');
        }
        match rng.u8(..4) {
            0 => out.push('!'),
            1 => {
                out.push('.');
                out.push_str(ident(rng));
            }
            2 => {
                out.push('[');
                out.push_str(wsnl(rng));
                gen_program_expr(rng, depth - 1, out);
                out.push_str(wsnl(rng));
                out.push(']');
            }
            _ => {
                out.push('(');
                let count = rng.usize(..3);
                for i in 0..count {
                    out.push_str(wsnl(rng));
                    if rng.u8(..4) == 0 {
                        out.push_str("...");
                    }
                    gen_program_expr(rng, depth - 1, out);
                    out.push_str(ws(rng));
                    if i + 1 < count || rng.u8(..2) == 0 {
                        out.push(',');
                        if rng.bool() {
                            out.push_str(ws(rng));
                        }
                        if rng.bool() {
                            out.push_str(nl(rng));
                        }
                    }
                }
                out.push_str(wsnl(rng));
                out.push(')');
            }
        }
    }

    if depth > 0 {
        const SYM_OPS: &[&str] = &[
            "+", "-", "*", "/", "%", "^", ".==", ".!=", ".<=", ".<", ".>=", ".>", "==", "!=", "<=",
            "<", ">=", ">", "&&", "||", "??",
        ];
        const NAT_OPS: &[&str] = &["and", "or", "via", "into", "where"];

        let ops = rng.usize(..4);
        for _ in 0..ops {
            if rng.u8(..3) == 0 {
                out.push_str(if rng.bool() { " " } else { nl(rng) });
                out.push_str(pick(rng, NAT_OPS));
                out.push_str(if rng.u8(..3) == 0 {
                    nl(rng)
                } else if rng.bool() {
                    " "
                } else {
                    "\t"
                });
            } else {
                out.push_str(wsnl(rng));
                out.push_str(pick(rng, SYM_OPS));
                out.push_str(wsnl(rng));
            }
            gen_program_expr(rng, depth - 1, out);
        }
    }
}

fn gen_program(rng: &mut Rng) -> String {
    let mut out = String::new();
    let count = rng.usize(..4);

    for i in 0..count {
        out.push_str(ws(rng));
        match rng.u8(..4) {
            0 => out.push_str("// comment é🎉"),
            1 => {
                out.push_str("output");
                out.push_str(wsnl(rng));
                out.push_str(ident(rng));
                if rng.bool() {
                    out.push_str(ws(rng));
                    out.push('=');
                    out.push_str(wsnl(rng));
                    gen_program_expr(rng, 3, &mut out);
                }
            }
            _ => gen_program_expr(rng, 3, &mut out),
        }
        if rng.u8(..3) == 0 {
            out.push_str(ws(rng));
            out.push_str("// trailing é");
        }
        if i + 1 < count || rng.bool() {
            out.push_str(nl(rng));
        }
    }

    out
}

#[test]
fn fast_parser_matches_pest_on_generated_and_mutated_programs() {
    let targeted = [
        "1.",
        "1.0",
        "1.e3",
        "1.+2",
        "1.a",
        "1_+2",
        "1_-2",
        "1__2",
        "1__+2",
        "1.to_string",
        "0x1_2",
        "0b1_0",
        "+0x1",
        "-0x1",
        "+0b1",
        "-0b1",
        "f(1, )",
        "f(1,\n)",
        "f(1, \n)",
        "f(1,//c\n)",
        "f(1, //c\n)",
        "(x, ) => x",
        "(x,\n) => x",
        "(x, \n) => x",
        "(x,//c\n) => x",
        "x => x via f",
        "x => x\nvia f",
        "x => x and y",
        "x => x or y",
        "x => (x via f)",
        "output x // hi",
        "output x = 1 // hi",
        "output x = 1\n// hi",
        "output x = \"a\nb\" // hi",
        "output x = \"a\rb\"",
        "\"é\rb\"\nx",
        "\"🎉\r\nb\"\r\nx",
        "// a\rb\nx",
        "a = 1; b = 2",
        "do { return 1; }",
        "do { ; return 1 }",
        "do { x = 1 // c\n return x }",
        "do { x = 1 // c; return x }",
        "do { return 1 // c\n}",
        "do {\n// c\nreturn 1\n}",
        "do { x = 1;; return x }",
        "do\n{\nreturn 1\n}",
        "[1, // c\n2]",
        "[1 // c\n, 2]",
        "{a: 1, // c\nb: 2}",
        "{a // c\n, b}",
        "{if: 1}",
        "{true: 1}",
        "{via: 1}",
        "{via}",
        "a.if",
        "a.true",
        "a.via",
        "a.into",
        "a.where",
        "#if",
        "#true",
        "#via",
        "#_",
        "via = 1",
        "into = 1",
        "where = 1",
        "output via = 1",
        "output via",
        "not -1",
        "-not 1",
        "!not 1",
        "not !1",
        "-1!",
        "-1^2",
        "2^-3",
        "2^+3",
        "1+-2",
        "1++2",
        "1--2",
        "...x",
        "a = b = 1",
        "a = x => x = 1",
        "if a then b else c via f",
        "x => if a then b else c via f",
        "x => a = b via f",
        "x => do { return a via f }",
        "a ^ b ?? c",
        "a ?? b ^ c",
        "(a ^ b) ?? c",
        "a ?? (b ^ c)",
        "0000000000000001",
        "999999999999999",
        "1000000000000000",
        "9007199254740993",
        "0e999",
        "0.0e999",
        "1e0000000000000000001",
        "-0",
        "+0",
        "-0.0",
        "1 .== 2",
        "1.==2",
        "1 .< 2",
        "1.<2",
        "a.b",
        "a .b",
        "1.e+0",
        "1.e-0",
        "0.e+1",
        "a via\nb",
        "a\nvia b",
        "a // c\nvia b",
        "a and\nb",
        "a\nand b",
        "x => x\nand y",
        "a = \n1",
        "output x = \n1",
    ];

    for source in targeted {
        assert_fast_parser_matches_pest(source);
    }

    let mut rng = Rng::with_seed(0xDEAD_BEEF_CAFE_0001);
    let mut corpus: Vec<String> = targeted.iter().map(|s| (*s).to_string()).collect();

    for _ in 0..4_000 {
        let source = gen_program(&mut rng);
        if assert_fast_parser_matches_pest(&source) && corpus.len() < 1_024 {
            corpus.push(source);
        }
    }

    const TOKENS: &[&[u8]] = &[
        b" ",
        b"\t",
        b"\n",
        b"\r",
        b"\r\n",
        b"//",
        b",",
        b";",
        b".",
        b"..",
        b"...",
        b":",
        b"?",
        b"??",
        b"!",
        b"=",
        b"=>",
        b"+",
        b"-",
        b"_",
        b"e",
        b"E",
        b"(",
        b")",
        b"[",
        b"]",
        b"{",
        b"}",
        "é".as_bytes(),
        "🎉".as_bytes(),
    ];

    for _ in 0..4_000 {
        let base = &corpus[rng.usize(..corpus.len())];
        let mut bytes = base.as_bytes().to_vec();
        let edits = 1 + rng.usize(..4);

        for _ in 0..edits {
            let pos = rng.usize(..=bytes.len());
            match rng.u8(..4) {
                0 if pos < bytes.len() => {
                    bytes.remove(pos);
                }
                1 if pos < bytes.len() => {
                    bytes[pos] = rng.u8(0x09..0x7f);
                }
                2 => {
                    let token = TOKENS[rng.usize(..TOKENS.len())];
                    bytes.splice(pos..pos, token.iter().copied());
                }
                _ if bytes.len() >= 2 => {
                    let a = rng.usize(..bytes.len());
                    let b = rng.usize(..bytes.len());
                    bytes.swap(a, b);
                }
                _ => {}
            }
        }

        if let Ok(source) = std::str::from_utf8(&bytes) {
            assert_fast_parser_matches_pest(source);
        }
    }
}

fn gen_roundtrip_expr(rng: &mut Rng, depth: usize) -> String {
    if depth == 0 {
        return pick(
            rng,
            &[
                "a", "b", "c", "1", "2", "true", "false", "null", "\"hi\"", "[]", "{}",
            ],
        )
        .to_string();
    }

    match rng.u8(..10) {
        0..=3 => {
            const OPS: &[&str] = &[
                "+", "-", "*", "/", "%", "^", "??", "==", "!=", "<", "<=", ">", ">=", ".==", ".!=",
                ".<", ".<=", ".>", ".>=", "&&", "||", "and", "or", "via", "into", "where",
            ];
            let op = pick(rng, OPS);
            let left = gen_roundtrip_expr(rng, depth - 1);
            let right = gen_roundtrip_expr(rng, depth - 1);
            let left = if rng.bool() { format!("({left})") } else { left };
            let right = if rng.bool() { format!("({right})") } else { right };
            format!("{left} {op} {right}")
        }
        4 => {
            let op = pick(rng, &["-", "!", "not "]);
            let inner = gen_roundtrip_expr(rng, depth - 1);
            if rng.bool() {
                format!("{op}({inner})")
            } else {
                format!("{op}{inner}")
            }
        }
        5 => {
            let inner = gen_roundtrip_expr(rng, depth - 1);
            let inner = if rng.bool() { format!("({inner})") } else { inner };
            match rng.u8(..4) {
                0 => format!("{inner}!"),
                1 => format!("{inner}.f"),
                2 => format!("{inner}[0]"),
                _ => format!("{inner}(x)"),
            }
        }
        6 => format!(
            "if {} then {} else {}",
            gen_roundtrip_expr(rng, depth - 1),
            gen_roundtrip_expr(rng, depth - 1),
            gen_roundtrip_expr(rng, depth - 1)
        ),
        7 => format!("x => ({})", gen_roundtrip_expr(rng, depth - 1)),
        8 => format!("x = {}", gen_roundtrip_expr(rng, depth - 1)),
        _ => format!("do {{ return {} }}", gen_roundtrip_expr(rng, depth - 1)),
    }
}

fn assert_roundtrip(source: &str) {
    let orig = pest_expr(source).unwrap_or_else(|| panic!("failed to parse fixture: {source:?}"));
    let empty_scope = IndexMap::new();

    for (label, rendered) in [
        ("expr_to_source", expr_to_source(&orig)),
        (
            "expr_to_source_with_scope",
            expr_to_source_with_scope(&orig, &empty_scope),
        ),
        ("format_expr(80)", format_expr(&orig, Some(80))),
        ("format_expr(20)", format_expr(&orig, Some(20))),
    ] {
        let reparsed = pest_expr(rendered.trim()).unwrap_or_else(|| {
            panic!("{label} produced unparseable output for {source:?}: {rendered:?}")
        });
        assert_eq!(
            reparsed.node, orig.node,
            "{label} changed AST for {source:?} -> {rendered:?}"
        );
    }
}

#[test]
fn source_and_formatter_roundtrip_preserve_ast() {
    let targeted = [
        "a ^ b ?? c",
        "a ?? b ^ c",
        "(a ^ b) ?? c",
        "a ^ (b ?? c)",
        "(a ?? b) ^ c",
        "a ?? (b ^ c)",
        "(a ^ b) ^ c",
        "a ^ (b ^ c)",
        "a + (b + c)",
        "c < (true == true)",
        "a and (b or c)",
        "a via (b where c)",
        "x => (a via f)",
        "x => ((a via f) and b)",
        "(x => x + 1) + 2",
        "(x => x + 1) via f",
        "(x => if a then b else c) via f",
        "(a + (x => x)) + b",
        "(if a then 1 else 2) == do { return 2 }",
        "(x = 1) * 2",
        "-(a + b)",
        "-(2 ^ 3)",
        "(!b)[0]",
        "(a .!= b)!",
        "(a ^ b)(x)",
        "(if a then b else c).f",
        "(x = f)(1)",
        "(-(if a then 1 else 2)) + 3",
    ];

    for source in targeted {
        assert_roundtrip(source);
    }

    let mut rng = Rng::with_seed(0xA57_5002);
    for _ in 0..4_000 {
        let source = gen_roundtrip_expr(&mut rng, 2);
        if pest_expr(&source).is_some() {
            assert_roundtrip(&source);
        }
    }
}

fn parse_one(source: &str) -> SpannedExpr {
    let stmts = parse_program(source).unwrap_or_else(|| panic!("fast_parser deferred: {source:?}"));
    match stmts.into_iter().next().unwrap() {
        Statement::Expression(expr) => expr,
        other => panic!("expected expression for {source:?}, got {other:?}"),
    }
}

fn edge_f64s() -> Vec<f64> {
    let mut values = vec![
        0.0,
        -0.0,
        1.0,
        -1.0,
        2.0,
        -2.0,
        3.0,
        -3.0,
        0.5,
        -0.5,
        0.25,
        -0.25,
        0.1,
        -0.1,
        1.5,
        -1.5,
        2.5,
        -2.5,
        7.0,
        -7.0,
        10.0,
        -10.0,
        f64::MIN_POSITIVE,
        -f64::MIN_POSITIVE,
        f64::from_bits(1),
        -f64::from_bits(1),
        f64::from_bits(0x000f_ffff_ffff_ffff),
        -f64::from_bits(0x000f_ffff_ffff_ffff),
        f64::MAX,
        f64::MIN,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NAN,
        f64::from_bits(0xfff8_0000_0000_0000),
        f64::from_bits(0x7ff0_0000_0000_0001),
        0.0001,
        0.00009999999999999999,
        0.00010000000000000002,
        -0.0001,
        -0.00009999999999999999,
        999.0,
        1000.0,
        999_999.0,
        1_000_000.0,
        999_999_999_999_999.0,
        -999_999_999_999_999.0,
        1_000_000_000_000_000.0,
        -1_000_000_000_000_000.0,
        ((1u64 << 31) - 1) as f64,
        (1u64 << 31) as f64,
        -((1u64 << 31) as f64),
        ((1u64 << 32) - 1) as f64,
        (1u64 << 32) as f64,
        ((1u64 << 32) + 1) as f64,
        -(((1u64 << 32) - 1) as f64),
        -((1u64 << 32) as f64),
        ((1u64 << 52) - 1) as f64,
        (1u64 << 52) as f64,
        ((1u64 << 53) - 1) as f64,
        (1u64 << 53) as f64,
        ((1u64 << 53) + 2) as f64,
        -(((1u64 << 53) - 1) as f64),
        -((1u64 << 53) as f64),
        -(((1u64 << 53) + 2) as f64),
        i64::MAX as f64,
        i64::MIN as f64,
        (i64::MIN as f64).next_up(),
        (i64::MIN as f64).next_down(),
        (i64::MAX as f64).next_down(),
        (i64::MAX as f64).next_up(),
        u64::MAX as f64,
        65535.0,
        65536.0,
        65537.0,
    ];

    for base in [1.0f64, 2.0, 10.0, 4_294_967_296.0, 1e15, 9_007_199_254_740_992.0] {
        values.push(base.next_down());
        values.push(base.next_up());
        values.push((-base).next_down());
        values.push((-base).next_up());
    }

    values
}

fn same_f64(a: f64, b: f64) -> bool {
    (a.is_nan() && b.is_nan()) || a.to_bits() == b.to_bits()
}

fn eval_with_numbers(expr: &SpannedExpr, bindings: &[(&str, f64)]) -> (Rc<RefCell<Heap>>, Value) {
    let heap = Rc::new(RefCell::new(Heap::new()));
    let env = Environment::new();
    for (name, value) in bindings {
        env.insert(Symbol::intern(name), Value::Number(*value));
    }

    let result = evaluate_ast(expr, Rc::clone(&heap), Rc::new(env), 0, Rc::from("")).unwrap();
    (heap, result)
}

fn eval_num(expr: &SpannedExpr, bindings: &[(&str, f64)]) -> f64 {
    match eval_with_numbers(expr, bindings).1 {
        Value::Number(n) => n,
        other => panic!("expected number, got {other:?}"),
    }
}

fn eval_bool(expr: &SpannedExpr, bindings: &[(&str, f64)]) -> bool {
    match eval_with_numbers(expr, bindings).1 {
        Value::Bool(b) => b,
        other => panic!("expected bool, got {other:?}"),
    }
}

#[test]
fn numeric_remainder_division_and_display_match_f64() {
    let edges = edge_f64s();
    let mod_expr = parse_one("x % y");

    for &x in &edges {
        for &y in &edges {
            let got = eval_num(&mod_expr, &[("x", x), ("y", y)]);
            let expected = x % y;
            assert!(
                same_f64(got, expected),
                "{x:?} % {y:?}: got {got:?} ({:#x}), expected {expected:?} ({:#x})",
                got.to_bits(),
                expected.to_bits()
            );
        }
    }

    let divisors: [f64; 19] = [
        0.0,
        -0.0,
        1.0,
        2.0,
        3.0,
        4.0,
        5.0,
        7.0,
        8.0,
        10.0,
        16.0,
        0.5,
        0.25,
        65_535.0,
        65_536.0,
        -2.0,
        -3.0,
        4_294_967_295.0,
        4_294_967_296.0,
    ];

    for d in divisors {
        let lit = if d == 0.0 && d.is_sign_negative() {
            "-0.0".to_string()
        } else {
            format!("{d:?}")
        };
        let e_mod = parse_one(&format!("x % ({lit})"));
        let e_div = parse_one(&format!("x / ({lit})"));
        let e_rem0 = parse_one(&format!("x % ({lit}) == 0"));
        let e_rem1 = parse_one(&format!("x % ({lit}) == 1"));
        let e_rem_neg1 = parse_one(&format!("x % ({lit}) == -1"));
        let e_rem_ne0 = parse_one(&format!("x % ({lit}) != 0"));

        for &x in &edges {
            let got_mod = eval_num(&e_mod, &[("x", x)]);
            assert!(same_f64(got_mod, x % d), "literal {x:?} % {d:?}");

            let got_div = eval_num(&e_div, &[("x", x)]);
            assert!(same_f64(got_div, x / d), "literal {x:?} / {d:?}");

            for (rem, expr) in [(0.0, &e_rem0), (1.0, &e_rem1), (-1.0, &e_rem_neg1)] {
                assert_eq!(
                    eval_bool(expr, &[("x", x)]),
                    (x % d) == rem,
                    "literal {x:?} % {d:?} == {rem:?}"
                );
            }
            assert_eq!(
                eval_bool(&e_rem_ne0, &[("x", x)]),
                (x % d) != 0.0,
                "literal {x:?} % {d:?} != 0"
            );
        }
    }

    let mut rng = Rng::with_seed(0x1234_5678_9ABC_DEF0);
    for _ in 0..2_000 {
        let x = f64::from_bits(rng.u64(..));
        let y = f64::from_bits(rng.u64(..));
        let got = eval_num(&mod_expr, &[("x", x), ("y", y)]);
        assert!(same_f64(got, x % y), "random {x:?} % {y:?}");
    }

    let to_str_expr = parse_one("to_string(x)");
    for &x in &edges {
        let (heap, value) = eval_with_numbers(&to_str_expr, &[("x", x)]);
        let got = value.stringify_internal(&heap.borrow());
        let expected = x.to_string();
        if !(x == 0.0 && x.is_sign_negative() && (got == "-0" || got == "0")) {
            assert_eq!(got, expected, "to_string({x:?})");
        }

        let display = format_display_number(x);
        if x.is_finite()
            && x.fract() == 0.0
            && x.abs() < 1e15
            && !(x == 0.0 && x.is_sign_negative())
        {
            assert_eq!(display.replace(',', ""), expected, "format_display_number({x:?})");
        }
    }

    let pow2_samples = [
        0.0,
        -0.0,
        1.0,
        -1.0,
        f64::MIN_POSITIVE,
        f64::from_bits(1),
        f64::MAX,
        f64::INFINITY,
        f64::NAN,
    ];

    for shift in -1074i32..=1023 {
        let d = 2.0f64.powi(shift);
        let e_div = parse_one(&format!("x / {d:?}"));
        for &x in &pow2_samples {
            let got = eval_num(&e_div, &[("x", x)]);
            assert!(same_f64(got, x / d), "{x:?} / 2^{shift}");
        }
    }
}

fn eval_program_fast(name: &str, source: &str) {
    let stmts = parse_program(source).unwrap_or_else(|| panic!("fast_parser deferred {name}"));
    let heap = Rc::new(RefCell::new(Heap::new()));
    let env = Rc::new(Environment::new());
    let src_rc: Rc<str> = Rc::from(source);
    let mut last = Value::Null;

    for stmt in stmts {
        if let Statement::Expression(expr) = stmt {
            last = evaluate_statement(
                &expr,
                Rc::clone(&heap),
                Rc::clone(&env),
                Rc::clone(&src_rc),
                &mut [&mut last],
            )
            .unwrap_or_else(|err| panic!("{name}: {err}"));

            if let Expr::Assignment { ident, .. } = expr.node {
                env.insert(ident, last);
            }
        }
    }
}

#[test]
fn self_aliasing_containers_and_vm_compaction_programs() {
    let mut xs = List::new(vec![Value::Number(1.0)]);
    for i in 2..=9 {
        xs = xs.followed_by(&[Value::Number(i as f64)]);
    }
    let sub = xs.slice(0..5);
    assert_eq!(xs.followed_by(sub.as_slice()).len(), 14);
    assert_eq!(xs.followed_by(xs.as_slice()).len(), 18);

    let mut vec = Vec::with_capacity(16);
    vec.extend([1.0, 2.0, 3.0, 4.0].map(Value::Number));
    let zs = List::new(vec);
    assert_eq!(zs.followed_by(zs.as_slice()).len(), 8);

    let mut text = Text::from("abcdefghij");
    for _ in 0..5 {
        text = text.followed_by("0123456789");
    }
    assert_eq!(text.followed_by(&text[0..4]).len(), 64);
    assert_eq!(text.followed_by(&text).len(), 120);

    let programs = [
        (
            "list_growth_and_sharing",
            "xs = reduce(range(40), (acc, i) => [...acc, i * 2], [])\n\
             ys = tail(tail(xs))\n\
             zs = [...xs, 999]\n\
             ws = [...ys, 888]\n\
             a = sum(xs via x => x + 1)\n\
             b = sum(ys where (v, i) => i % 2 == 0)\n\
             c = sum(zs) + sum(ws)\n\
             [a, b, c]",
        ),
        (
            "nested_records_and_forks",
            "r0 = {}\n\
             r1 = {...r0, a: 1, b: 2, c: 3, d: 4, e: 5, f: 6, g: 7, h: 8, i: 9, j: 10}\n\
             r2 = {...r1, k: 11}\n\
             r3 = {...r1, m: 12}\n\
             r4 = {...r2, a: 100}\n\
             ks = entries(r4) via pair => pair[0]\n\
             vs = entries(r4) via (pair, idx) => pair[1] + idx\n\
             [r1.a, r2.k, r3.m, r4.a, len(ks), sum(vs)]",
        ),
        (
            "text_growth_and_slicing",
            "s = reduce(range(30), (acc, i) => acc + to_string(i) + '-', '')\n\
             t = slice(s, 3, 25)\n\
             u = s + 'end'\n\
             [len(s), len(t), len(u), t < u, t == slice(s, 3, 25)]",
        ),
        (
            "list_iter_compact_and_append",
            "xs = reduce(range(9), (acc, i) => [...acc, [i, 's_' + to_string(i)]], [])\n\
             ys = xs via x => [...xs, [x[0] + 100, 't_' + to_string(x[0])]]\n\
             zs = xs where (x, i) => len([...xs, ...slice(xs, 0, 3), [i]]) > 10\n\
             [len(xs), len(ys), len(ys[0]), len(zs), ys[8][9][0]]",
        ),
        (
            "nested_list_iter_compact",
            "xs = range(6) via i => {k: i, v: [i, i + 1, i + 2]}\n\
             out = xs via a => (xs via b => (a.v[0] + b.v[2]))\n\
             out2 = map(xs, a => reduce(xs, (acc, b) => [...acc, a.k * 10 + b.k], []))\n\
             [len(out), len(out2), out2[5][5]]",
        ),
        (
            "record_iter_compact",
            "r = reduce(range(12), (acc, i) => {...acc, ['k' + to_string(i)]: [i, 'val_' + to_string(i)]}, {})\n\
             a = entries(r) via pair => ({...r, [pair[0]]: [pair[1][0] + 1], extra: [1, 2, 3]})\n\
             b = keys(r) via k => r[k][0]\n\
             c = values(r) via v => v[1]\n\
             [len(a), sum(b), len(c), a[0].k0[0]]",
        ),
        (
            "tail_call_compact",
            "loop = (n, a, b, c, d) => if n == 0 then [len(a), b.v, len(c), d] else loop(n - 1, [...a, [n]], {v: b.v + n, pad: [n]}, c + 'x', d + n)\n\
             loop(15, [], {v: 0, pad: []}, 'start_', 0)",
        ),
        (
            "builtins_compact",
            "xs = range(15) via i => [i % 4, 'label_' + to_string(i % 5)]\n\
             u = unique(xs)\n\
             f = flatten(u)\n\
             z = zip(range(10), xs, ['a', 'b'])\n\
             ch = chunk(f, 3)\n\
             cb = count_by(xs, p => p[1])\n\
             [len(u), len(f), len(z), len(ch), cb.label_0]",
        ),
        (
            "field_cache_compact",
            "get_a = rec => rec.a\n\
             res = range(20) via i => get_a({a: [i], ['d_' + to_string(i)]: [i, i + 1]})\n\
             sum(res via x => x[0])",
        ),
        (
            "shared_slice_iter_compact",
            "make = n => do {\n\
               big = reduce(range(70), (acc, i) => [...acc, [i]], [])\n\
               small = slice(big, 65, 70)\n\
               return small via x => [x[0], ...slice(small, 0, 2)]\n\
             }\n\
             make(1)",
        ),
        (
            "closure_serialize_compact",
            "base = [1, 2, 3]\n\
             rec = {x: 10, y: 'hello_world_long_string_value'}\n\
             f = (a, b?) => a + (b ?? rec.x) + sum(base)\n\
             [f(5), f(5, 20), to_string(f)]",
        ),
        (
            "record_fork_compact",
            "base = reduce(range(10), (acc, i) => {...acc, ['key_' + to_string(i)]: [i]}, {})\n\
             forks = range(12) via i => {...base, ['branch_' + to_string(i)]: [i * 2]}\n\
             sum(range(12) via i => forks[i]['branch_' + to_string(i)][0] + forks[i].key_0[0])",
        ),
        (
            "forlist_garbage_compact",
            "outer = range(8) via i => [i, [i + 1]]\n\
             outer via item => do {\n\
               tmp = range(10) via j => [j, j + 1, j + 2]\n\
               return item[0] + item[1][0] + len(tmp)\n\
             }",
        ),
        (
            "self_spread_in_place",
            "xs = reduce(range(5), (acc, i) => [...acc, [i]], [])\n\
             ys = [...xs, ...slice(xs, 0, 3)]\n\
             zs = [...xs, ...xs]\n\
             [len(xs), len(ys), len(zs)]",
        ),
        (
            "queue_trimming",
            "reduce(range(40), (acc, i) => [...tail(acc), i], [0, 1, 2, 3])",
        ),
        (
            "dynamic_long_record_keys",
            "r = reduce(range(20), (acc, i) => {...acc, ['very_long_key_name_' + to_string(i)]: i * i}, {})\n\
             sum(range(20) via i => r['very_long_key_name_' + to_string(i)])",
        ),
    ];

    for (name, source) in programs {
        eval_program_fast(name, source);
    }

    let error_programs = [
        "1 + 'a'",
        "[1, 2, 3] where x => x",
        "range(10) via x => if x == 5 then 1 + 'boom' else {a: [x, x]}",
        "reduce(range(10), (acc, i) => if i == 6 then unknown_var else [...acc, i], [])",
        "5 .< [1, 2]",
    ];

    for source in error_programs {
        let stmts = parse_program(source).unwrap_or_else(|| panic!("deferred error case: {source}"));
        let heap = Rc::new(RefCell::new(Heap::new()));
        let env = Rc::new(Environment::new());
        let src_rc: Rc<str> = Rc::from(source);
        let failed = stmts.into_iter().any(|stmt| match stmt {
            Statement::Expression(expr) => evaluate_statement(
                &expr,
                Rc::clone(&heap),
                Rc::clone(&env),
                Rc::clone(&src_rc),
                &mut [],
            )
            .is_err(),
            _ => false,
        });
        assert!(failed, "expected runtime error for {source:?}");
    }
}
