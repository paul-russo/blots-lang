#[cfg(blots_pools)]
mod allocator;
mod cli;
mod commands;
mod highlighter;

use blots_core::ast::{Expr, Spanned};
use blots_core::environment::Environment;
use blots_core::expressions::{
    evaluate_statement, evaluate_statement_pairs, pairs_to_expr_with_comments,
    validate_portable_value,
};
use blots_core::fast_parser::{Statement, parse_program};
use blots_core::formatter::format_expr;
use blots_core::functions::{
    clear_function_call_stats, get_function_call_stats, set_profiling_enabled,
};
use blots_core::heap::Heap;
use blots_core::intern::Symbol;
use blots_core::json::{self, Inputs};
use blots_core::parser::{Rule, get_pairs};
use blots_core::stats::ProfilingSummary;
use blots_core::values::Value;
use clap::CommandFactory;
use clap_complete::{Shell, generate, shells::*};
use cli::Args;
use commands::{CommandResult, exec_command, is_command};
use highlighter::BlotsHighlighter;
use indexmap::IndexMap;
use rustyline::Editor;
use std::cell::RefCell;
use std::fs;
use std::io::{self, BufWriter, IsTerminal, Read, Write};
use std::rc::Rc;
use std::sync::LazyLock;

#[cfg(blots_pools)]
#[global_allocator]
static ALLOCATOR: allocator::Allocator = allocator::Allocator;

static ARGS: LazyLock<Args> = LazyLock::new(Args::from_env);

/// Strip leading Unicode byte order marks (UTF-8 BOMs). Windows PowerShell 5.1 writes
/// a BOM by default for `-Encoding utf8` and can prepend one or more BOMs when piping
/// text under UTF-8 encoding settings.
fn strip_leading_boms(text: &str) -> &str {
    text.trim_start_matches('\u{feff}')
}

/// Decode a UTF-16 byte stream (after its BOM) into a UTF-8 string.
fn decode_utf16(bytes: &[u8], from_bytes: fn([u8; 2]) -> u16) -> io::Result<String> {
    if bytes.len() % 2 != 0 {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "stream did not contain valid UTF-16 (odd byte length)",
        ));
    }

    let units = bytes
        .chunks_exact(2)
        .map(|chunk| from_bytes([chunk[0], chunk[1]]));

    char::decode_utf16(units)
        .collect::<Result<String, _>>()
        .map_err(|e| {
            io::Error::new(
                io::ErrorKind::InvalidData,
                format!("stream did not contain valid UTF-16: {}", e),
            )
        })
}

/// Decode raw CLI input bytes as UTF-16 when a UTF-16 BOM is present, or UTF-8 otherwise.
/// Windows PowerShell 5.1 writes UTF-16LE with a BOM by default for `>` and `Out-File`.
fn decode_text(bytes: Vec<u8>) -> io::Result<String> {
    if let Some(rest) = bytes.strip_prefix(&[0xFF, 0xFE]) {
        return decode_utf16(rest, u16::from_le_bytes);
    }

    if let Some(rest) = bytes.strip_prefix(&[0xFE, 0xFF]) {
        return decode_utf16(rest, u16::from_be_bytes);
    }

    String::from_utf8(bytes).map_err(|e| io::Error::new(io::ErrorKind::InvalidData, e))
}

/// Read a UTF-8 or BOM-marked UTF-16 file from disk.
fn read_text_file(path: &str) -> io::Result<String> {
    decode_text(fs::read(path)?)
}

/// Read UTF-8 or BOM-marked UTF-16 text from standard input.
fn read_text_stdin() -> io::Result<String> {
    let mut bytes = Vec::new();
    io::stdin().read_to_end(&mut bytes)?;
    decode_text(bytes)
}

/// Disable ANSI styling when stdout is not a terminal or `NO_COLOR` is set and non-empty.
/// Without this, `yansi` probes `CONOUT$` on Windows and can write escape codes into pipes.
fn configure_colors() -> bool {
    let no_color = std::env::var_os("NO_COLOR").is_some_and(|value| !value.is_empty());
    if no_color || !io::stdout().is_terminal() {
        yansi::disable();
        return false;
    }

    true
}

/// Parse JSON string into an IndexMap of Values
fn parse_json_inputs(
    json_str: &str,
    heap: &RefCell<Heap>,
    source: &str,
    unnamed_counter: &mut usize,
) -> Result<IndexMap<String, Value>, String> {
    let json_str = strip_leading_boms(json_str);
    let inputs = json::read_inputs(json_str, &mut heap.borrow_mut())
        .map_err(|e| format!("[input error] Failed to parse JSON from {}: {}", source, e))?;

    let mut inputs_map: IndexMap<String, Value> = IndexMap::new();

    match inputs {
        Inputs::Named(entries) => inputs_map.extend(entries),
        // If not an object, wrap in a record with a unique key
        Inputs::Unnamed(Some(value)) => {
            let key = format!("value_{}", *unnamed_counter + 1);
            *unnamed_counter += 1;
            inputs_map.insert(key, value);
        }
        Inputs::Unnamed(None) => {}
    }

    Ok(inputs_map)
}

/// The outputs of a program: the JSON text of each value, under its name, in the order the
/// names were first recorded in.
type Outputs = IndexMap<String, String>;

/// Write `outputs` to `writer` as one JSON object.
fn write_outputs_to(writer: &mut impl Write, outputs: &Outputs) -> io::Result<()> {
    writer.write_all(b"{")?;

    for (position, (name, json)) in outputs.iter().enumerate() {
        if position > 0 {
            writer.write_all(b",")?;
        }

        serde_json::to_writer(&mut *writer, name)?;
        writer.write_all(b":")?;
        writer.write_all(json.as_bytes())?;
    }

    writer.write_all(b"}")
}

/// Write outputs to file or stdout
fn write_outputs(outputs: &Outputs, output_path: Option<&String>) {
    if let Some(path) = output_path {
        // Write to file
        match fs::File::create(path) {
            Ok(file) => {
                let mut writer = BufWriter::new(file);
                let written = write_outputs_to(&mut writer, outputs).and_then(|()| writer.flush());

                if let Err(e) = written {
                    eprintln!("[output error] Failed to write to file {}: {}", path, e);
                    std::process::exit(1);
                }
                eprintln!("Output saved to {}", path);
            }
            Err(e) => {
                eprintln!("[output error] Failed to create file {}: {}", path, e);
                std::process::exit(1);
            }
        }
    } else {
        // Write to stdout
        let mut writer = BufWriter::new(io::stdout().lock());
        let written = write_outputs_to(&mut writer, outputs)
            .and_then(|()| writer.write_all(b"\n"))
            .and_then(|()| writer.flush());

        if let Err(e) = written {
            panic!("failed printing to stdout: {}", e);
        }
    }
}

/// Record `value` as the output called `name`, or exit if it cannot leave the program.
fn record_output(
    name: &str,
    value: &Value,
    heap: &Rc<RefCell<Heap>>,
    bindings: &Rc<Environment>,
    outputs: &mut Outputs,
) {
    if let Err(e) = validate_portable_value(value, &heap.borrow(), bindings) {
        eprintln!("[output error] {}", e);
        std::process::exit(1);
    }

    if let Ok(text) = json::to_text(value, &heap.borrow()) {
        outputs.insert(name.to_string(), text);
    }
}

/// Evaluate the statements of a program that `parse_program` read, in order.
fn evaluate_statements(
    statements: Vec<Statement>,
    source: &str,
    heap: &Rc<RefCell<Heap>>,
    bindings: &Rc<Environment>,
    outputs: &mut Outputs,
) {
    let source: Rc<str> = source.into();

    for statement in statements {
        match statement {
            Statement::Expression(expr) => {
                let result = evaluate_statement(
                    &expr,
                    Rc::clone(heap),
                    Rc::clone(bindings),
                    Rc::clone(&source),
                    &mut [],
                );

                if let Err(error) = result {
                    println!("[evaluation error] {}", error);
                    std::process::exit(1);
                }
            }
            Statement::Output {
                name,
                expr,
                assigns,
            } => {
                let result = evaluate_statement(
                    &expr,
                    Rc::clone(heap),
                    Rc::clone(bindings),
                    Rc::clone(&source),
                    &mut [],
                );

                if assigns {
                    if let Ok(value) = &result {
                        record_output(name.as_str(), value, heap, bindings, outputs);
                    }
                } else if let Some(value) = bindings.get(name) {
                    record_output(name.as_str(), &value, heap, bindings, outputs);
                }

                if let Err(error) = result {
                    println!("[evaluation error] {}", error);
                    std::process::exit(1);
                }
            }
            Statement::Comment => {}
        }

        // Statement boundary: safe point to reclaim heap garbage, since only the root
        // bindings (and the pinned constants record) need to survive past this point.
        heap.borrow_mut().compact_if_grown(bindings, &mut []);
    }
}

/// Evaluate Blots source code and collect outputs
fn evaluate_source(
    source: &str,
    heap: &Rc<RefCell<Heap>>,
    bindings: &Rc<Environment>,
    outputs: &mut Outputs,
) -> Result<(), String> {
    if let Some(statements) = parse_program(source) {
        evaluate_statements(statements, source, heap, bindings, outputs);
        return Ok(());
    }

    let pairs = get_pairs(source).map_err(|e| format!("Parse error: {}", e))?;

    pairs.for_each(|pair| match pair.as_rule() {
        Rule::statement => {
            if let Some(inner_pair) = pair.into_inner().next() {
                match inner_pair.as_rule() {
                    Rule::expression => {
                        let result = evaluate_statement_pairs(
                            inner_pair.into_inner(),
                            Rc::clone(heap),
                            Rc::clone(bindings),
                            source,
                            &mut [],
                        );

                        if let Err(error) = result {
                            println!("[evaluation error] {}", error);
                            std::process::exit(1);
                        }
                    }
                    Rule::output_declaration => {
                        let inner_pairs_clone = inner_pair.clone().into_inner();

                        let result = evaluate_statement_pairs(
                            inner_pair.clone().into_inner(),
                            Rc::clone(heap),
                            Rc::clone(bindings),
                            source,
                            &mut [],
                        );

                        for pair in inner_pairs_clone {
                            match pair.as_rule() {
                                Rule::identifier => {
                                    let identifier = pair.as_str();
                                    if let Some(value) = bindings.get(Symbol::intern(identifier)) {
                                        // Validate that the value is portable
                                        if let Err(e) = validate_portable_value(
                                            &value,
                                            &heap.borrow(),
                                            bindings,
                                        ) {
                                            eprintln!("[output error] {}", e);
                                            std::process::exit(1);
                                        } else if let Ok(text) =
                                            json::to_text(&value, &heap.borrow())
                                        {
                                            outputs.insert(identifier.to_string(), text);
                                        }
                                    }
                                    break;
                                }
                                Rule::assignment => {
                                    if let Some(ident_pair) = pair.into_inner().next() {
                                        let identifier = ident_pair.as_str();
                                        if let Ok(value) = &result {
                                            if let Err(e) = validate_portable_value(
                                                value,
                                                &heap.borrow(),
                                                bindings,
                                            ) {
                                                eprintln!("[output error] {}", e);
                                                std::process::exit(1);
                                            } else if let Ok(text) =
                                                json::to_text(value, &heap.borrow())
                                            {
                                                outputs.insert(identifier.to_string(), text);
                                            }
                                        }
                                    }
                                    break;
                                }
                                _ => {}
                            }
                        }

                        if let Err(error) = result {
                            println!("[evaluation error] {}", error);
                            std::process::exit(1);
                        }
                    }
                    Rule::comment => {}
                    _ => unreachable!("unexpected rule: {:?}", inner_pair.as_rule()),
                }

                // Statement boundary: safe point to reclaim heap garbage, since only the root
                // bindings (and the pinned constants record) need to survive past this point.
                heap.borrow_mut().compact_if_grown(bindings, &mut []);
            }
        }
        Rule::EOI => {}
        rule => unreachable!("unexpected rule: {:?}", rule),
    });

    Ok(())
}

fn main() -> ! {
    // Handle shell completion generation
    if let Some(shell) = &ARGS.completions {
        let mut cmd = cli::Args::command();
        let name = "blots";
        match shell {
            Shell::Bash => generate(Bash, &mut cmd, name, &mut io::stdout()),
            Shell::Zsh => generate(Zsh, &mut cmd, name, &mut io::stdout()),
            Shell::Fish => generate(Fish, &mut cmd, name, &mut io::stdout()),
            Shell::PowerShell => generate(PowerShell, &mut cmd, name, &mut io::stdout()),
            Shell::Elvish => generate(Elvish, &mut cmd, name, &mut io::stdout()),
            _ => {
                eprintln!("Unsupported shell: {}", shell);
                std::process::exit(1);
            }
        }
        std::process::exit(0);
    }

    // Handle formatting
    if !ARGS.format.is_empty() {
        if ARGS.format.len() != 2 {
            eprintln!("Error: --format requires exactly 2 arguments: INPUT and OUTPUT");
            std::process::exit(1);
        }

        let input_path = &ARGS.format[0];
        let output_path = &ARGS.format[1];

        // Read input file
        let source = match read_text_file(input_path) {
            Ok(content) => content,
            Err(e) => {
                eprintln!("Error reading input file '{}': {}", input_path, e);
                std::process::exit(1);
            }
        };

        // Parse the source
        let pairs = match get_pairs(strip_leading_boms(&source)) {
            Ok(pairs) => pairs,
            Err(e) => {
                eprintln!("Parse error: {}", e);
                std::process::exit(1);
            }
        };

        // Format each statement
        let mut formatted_output = String::new();
        for pair in pairs {
            match pair.as_rule() {
                Rule::statement => {
                    if let Some(inner_pair) = pair.into_inner().next() {
                        match inner_pair.as_rule() {
                            Rule::expression => {
                                match pairs_to_expr_with_comments(inner_pair.into_inner()) {
                                    Ok(expr) => {
                                        let formatted = format_expr(&expr, None);
                                        formatted_output.push_str(&formatted);
                                        formatted_output.push('\n');
                                    }
                                    Err(e) => {
                                        eprintln!("Error converting to AST: {}", e);
                                        std::process::exit(1);
                                    }
                                }
                            }
                            Rule::output_declaration => {
                                match pairs_to_expr_with_comments(inner_pair.into_inner()) {
                                    Ok(inner_expr) => {
                                        // Wrap in Output expression
                                        let output_expr = Spanned::dummy(Expr::Output {
                                            expr: Box::new(inner_expr),
                                        });
                                        let formatted = format_expr(&output_expr, None);
                                        formatted_output.push_str(&formatted);
                                        formatted_output.push('\n');
                                    }
                                    Err(e) => {
                                        eprintln!("Error converting to AST: {}", e);
                                        std::process::exit(1);
                                    }
                                }
                            }
                            Rule::comment => {
                                // Preserve comments as-is
                                formatted_output.push_str(inner_pair.as_str());
                                formatted_output.push('\n');
                            }
                            _ => {}
                        }
                    }
                }
                Rule::EOI => {}
                _ => {}
            }
        }

        // Write to output file
        match fs::write(output_path, formatted_output) {
            Ok(_) => {
                println!("Formatted {} -> {}", input_path, output_path);
                std::process::exit(0);
            }
            Err(e) => {
                eprintln!("Error writing output file '{}': {}", output_path, e);
                std::process::exit(1);
            }
        }
    }

    let colors_enabled = configure_colors();

    // Save output path for REPL mode (before args is moved)
    let output_path = ARGS.output.clone();

    // Check if stdin is piped or interactive
    let is_piped = !io::stdin().is_terminal();
    let should_parse_piped_inputs = is_piped && !ARGS.evaluate;

    // Track if we've consumed piped input and need to reopen stdin
    let mut stdin_consumed = false;

    // Set up our memory
    let heap = Rc::new(RefCell::new(Heap::new()));
    let bindings = Rc::new(Environment::new());
    let mut outputs = Outputs::new();

    // Turn on per-call stats recording (off by default for performance) and start clean
    #[cfg(not(target_arch = "wasm32"))]
    if ARGS.profile {
        set_profiling_enabled(true);
        clear_function_call_stats();
    }

    // Collect inputs
    // Parse inputs from stdin and/or -i flag
    let mut inputs_map: IndexMap<String, Value> = IndexMap::new();
    let mut unnamed_counter: usize = 0;

    // First, read from stdin if available (piped inputs). The text is only needed until the
    // inputs are values of the heap, and is given back then: it can be as large as they are.
    if should_parse_piped_inputs {
        let stdin_content = match read_text_stdin() {
            Ok(content) => content,
            Err(e) => {
                eprintln!("[input error] Failed to read stdin: {}", e);
                std::process::exit(1);
            }
        };
        stdin_consumed = true;

        let trimmed = strip_leading_boms(&stdin_content);
        if !trimmed.trim().is_empty() {
            match parse_json_inputs(trimmed, &heap, "stdin", &mut unnamed_counter) {
                Ok(map) => inputs_map = map,
                Err(e) => {
                    eprintln!("{}", e);
                    std::process::exit(1);
                }
            }
        }
    }

    // Then, apply -i flag inputs (which override piped inputs)
    // Process each -i flag in order, with later ones overriding earlier ones
    for (index, inputs_str) in ARGS.input.iter().enumerate() {
        match parse_json_inputs(
            inputs_str,
            &heap,
            &format!("--input #{}", index + 1),
            &mut unnamed_counter,
        ) {
            Ok(map) => {
                // Merge with existing inputs (later --input override earlier ones)
                for (k, v) in map {
                    inputs_map.insert(k, v);
                }
            }
            Err(e) => {
                eprintln!("{}", e);
                #[cfg(windows)]
                if inputs_str.contains('{') && !inputs_str.contains('"') {
                    eprintln!(
                        r#"Hint: Windows PowerShell 5.1 strips double quotes from arguments passed to native commands. Escape them (e.g. '{{\"x\": 42}}'), pipe JSON through stdin, or use PowerShell 7.3+."#
                    );
                }
                std::process::exit(1);
            }
        }
    }

    let inputs_record = { heap.borrow_mut().insert_record(inputs_map) };

    bindings.insert(Symbol::intern("inputs"), inputs_record);

    // Check if we should evaluate from stdin with -e flag
    if ARGS.evaluate && ARGS.file_or_source.is_none() {
        // Read stdin as Blots source code
        if io::stdin().is_terminal() {
            eprintln!("Error: --evaluate requires piped input");
            std::process::exit(1);
        }

        let content = match read_text_stdin() {
            Ok(content) => content,
            Err(e) => {
                eprintln!("[input error] Failed to read stdin: {}", e);
                std::process::exit(1);
            }
        };

        if let Err(e) =
            evaluate_source(strip_leading_boms(&content), &heap, &bindings, &mut outputs)
        {
            eprintln!("{}", e);
            std::process::exit(1);
        }

        #[cfg(not(target_arch = "wasm32"))]
        if ARGS.profile {
            let stats = get_function_call_stats();
            if !stats.is_empty() {
                let summary = ProfilingSummary::from_stats(&stats);
                summary.print_summary();
            }
        }

        write_outputs(&outputs, ARGS.output.as_ref());
        std::process::exit(0);
    }

    if let Some(path_or_source) = &ARGS.file_or_source {
        let is_file = std::path::Path::new(path_or_source).exists();

        let content = if !is_file {
            // Treat the argument as inline Blots code
            path_or_source.clone()
        } else {
            // Treat as a file path
            read_text_file(path_or_source).unwrap_or_else(|e| {
                eprintln!("Error reading file '{}': {}", path_or_source, e);
                std::process::exit(1);
            })
        };

        if let Err(e) =
            evaluate_source(strip_leading_boms(&content), &heap, &bindings, &mut outputs)
        {
            eprintln!("{}", e);
            std::process::exit(1);
        }

        #[cfg(not(target_arch = "wasm32"))]
        if ARGS.profile {
            let stats = get_function_call_stats();
            if !stats.is_empty() {
                let summary = ProfilingSummary::from_stats(&stats);
                summary.print_summary();
            }
        }

        write_outputs(&outputs, ARGS.output.as_ref());
        std::process::exit(0);
    }

    // REPL mode

    // Check if stdin was consumed (piped input) - if so, we can't start an interactive REPL
    if stdin_consumed {
        eprintln!("Error: Cannot start Interactive Mode after reading piped input.");
        eprintln!();
        eprintln!(
            "When piping JSON data, you must also specify what to do with it, by specifying a .blots file to run:"
        );
        eprintln!("    echo '{{\"x\": 42}}' | blots myfile.blots");
        eprintln!();
        eprintln!(
            "If you want to provide inputs that you can use in an interactive session, you can use the --input (-i) flag:"
        );
        eprintln!("    blots --input '{{\"x\": 42, \"y\": \"hello\"}}'");
        eprintln!();
        eprintln!(
            "You can also pipe Blots code with --evaluate (-e). This can be combined with the -i flag:"
        );
        #[cfg(windows)]
        eprintln!(
            "    'output result = inputs.x + inputs.y' | blots --evaluate -i '{{\"x\": 42, \"y\": \"hello\"}}'"
        );
        #[cfg(not(windows))]
        eprintln!(
            "    echo -e 'output result = inputs.x + inputs.y' | blots --evaluate -i '{{\"x\": 42, \"y\": \"hello\"}}'"
        );

        // If outputs were collected, write them before exiting
        if !outputs.is_empty() || output_path.is_some() {
            write_outputs(&outputs, output_path.as_ref());
        }

        std::process::exit(1);
    }

    // Initialize rustyline editor for command history
    let mut editor_config = rustyline::Config::builder();
    if colors_enabled {
        // On Windows consoles where virtual terminal processing starts off, `yansi` caches
        // its one-time enable result while `rustyline` restores the mode it saw when
        // `readline` started. Probe `yansi` first so `rustyline` keeps colors enabled after
        // `readline` returns and results do not print raw escape sequences.
        let _ = yansi::is_enabled();
    } else {
        editor_config = editor_config.color_mode(rustyline::ColorMode::Disabled);
    }
    let mut rl: Option<Editor<BlotsHighlighter, rustyline::history::DefaultHistory>> =
        match Editor::with_config(editor_config.build()) {
            Ok(mut editor) => {
                // Set up syntax highlighting
                let highlighter = BlotsHighlighter::new(Rc::clone(&bindings));
                editor.set_helper(Some(highlighter));
                Some(editor)
            }
            Err(e) => {
                eprintln!("Error: Failed to initialize interactive editor: {}", e);
                std::process::exit(1);
            }
        };

    let mut accumulated_input = String::new();
    let mut continuation = false;

    // REPL loop
    loop {
        let prompt = if continuation { "... " } else { "> " };
        let line = if let Some(ref mut editor) = rl {
            // Use rustyline for interactive input with history
            match editor.readline(prompt) {
                Ok(input) => {
                    input + "\n" // Add newline to match read_line behavior
                }
                Err(rustyline::error::ReadlineError::Eof) => {
                    // EOF - print outputs and exit gracefully
                    if outputs.is_empty() && output_path.is_none() {
                        println!("{{}}");
                    } else {
                        write_outputs(&outputs, output_path.as_ref());
                    }
                    std::process::exit(0);
                }
                Err(rustyline::error::ReadlineError::Interrupted) => {
                    // Ctrl+C - print outputs and exit
                    if outputs.is_empty() && output_path.is_none() {
                        println!("{{}}");
                    } else {
                        write_outputs(&outputs, output_path.as_ref());
                    }
                    std::process::exit(0);
                }
                Err(e) => {
                    eprintln!("Error: Failed to read line: {}", e);
                    if stdin_consumed {
                        eprintln!(
                            "This may be because the terminal is not accessible after piped input."
                        );
                        eprintln!("Try using the -i flag instead: blots -i '{{\"x\": 42}}'");
                    }
                    std::process::exit(1);
                }
            }
        } else {
            // Fall back to basic stdin just in case
            let mut line = String::new();
            let bytes_read = std::io::stdin().read_line(&mut line).unwrap();

            // If we've reached EOF, exit
            if bytes_read == 0 {
                // Print outputs before exiting
                if outputs.is_empty() && output_path.is_none() {
                    println!("{{}}");
                } else {
                    write_outputs(&outputs, output_path.as_ref());
                }
                std::process::exit(0);
            }

            line
        };

        // Check for commands only on first line
        if !continuation && is_command(line.trim()) {
            match exec_command(line.trim()) {
                CommandResult::Quit => {
                    // Print outputs before exiting
                    if outputs.is_empty() && output_path.is_none() {
                        println!("{{}}");
                    } else {
                        write_outputs(&outputs, output_path.as_ref());
                    }
                    std::process::exit(0);
                }
                CommandResult::Continue => continue,
            }
        }

        // Accumulate the input
        accumulated_input.push_str(&line);

        // Try to parse the accumulated input
        let parse_result = get_pairs(&accumulated_input);

        // Check for continuation (unmatched brackets)
        if parse_result.is_err()
            && (accumulated_input.matches('(').count() > accumulated_input.matches(')').count()
                || accumulated_input.matches('[').count() > accumulated_input.matches(']').count()
                || accumulated_input.matches('{').count() > accumulated_input.matches('}').count())
        {
            continuation = true;
            continue;
        }

        // Add to history (for both successful and failed commands)
        if let Some(ref mut editor) = rl
            && !accumulated_input.trim().is_empty()
        {
            let _ = editor.add_history_entry(accumulated_input.trim());
        }

        let pairs = match parse_result {
            Ok(pairs) => pairs,
            Err(error) => {
                println!("[parse error] {}", error);
                accumulated_input.clear();
                continuation = false;
                continue;
            }
        };

        pairs.for_each(|pair| match pair.as_rule() {
            Rule::statement => {
                if let Some(inner_pair) = pair.into_inner().next() {
                    match inner_pair.as_rule() {
                        Rule::expression => {
                            let result = evaluate_statement_pairs(
                                inner_pair.into_inner(),
                                Rc::clone(&heap),
                                Rc::clone(&bindings),
                                &accumulated_input,
                                &mut [],
                            );

                            match result {
                                Ok(value) => {
                                    let value_str = value.stringify_external(&heap.borrow());

                                    println!(
                                        "{}",
                                        rl.as_ref()
                                            .unwrap()
                                            .helper()
                                            .unwrap()
                                            .highlight_result(&value_str)
                                    );
                                }
                                Err(error) => println!("[evaluation error] {}", error),
                            }
                        }
                        Rule::output_declaration => {
                            // Handle output declarations in REPL
                            let inner_pairs_clone = inner_pair.clone().into_inner();

                            // Evaluate the entire output declaration
                            let result = evaluate_statement_pairs(
                                inner_pair.clone().into_inner(),
                                Rc::clone(&heap),
                                Rc::clone(&bindings),
                                &accumulated_input,
                                &mut [],
                            );

                            // Extract the output name from the declaration
                            for pair in inner_pairs_clone {
                                match pair.as_rule() {
                                    Rule::identifier => {
                                        // output x - reference existing binding
                                        let identifier = pair.as_str();
                                        if let Some(value) =
                                            bindings.get(Symbol::intern(identifier))
                                        {
                                            // Validate that the value is portable
                                            if let Err(e) = validate_portable_value(
                                                &value,
                                                &heap.borrow(),
                                                &bindings,
                                            ) {
                                                eprintln!("[output error] {}", e);
                                            } else if let Ok(text) =
                                                json::to_text(&value, &heap.borrow())
                                            {
                                                outputs.insert(identifier.to_string(), text);
                                                println!("[output '{}' recorded]", identifier);
                                            }
                                        }
                                        break;
                                    }
                                    Rule::assignment => {
                                        // output x = expr - get the identifier from the assignment
                                        if let Some(ident_pair) = pair.into_inner().next() {
                                            let identifier = ident_pair.as_str();
                                            if let Ok(value) = &result {
                                                // Validate that the value is portable
                                                if let Err(e) = validate_portable_value(
                                                    value,
                                                    &heap.borrow(),
                                                    &bindings,
                                                ) {
                                                    eprintln!("[output error] {}", e);
                                                } else if let Ok(text) =
                                                    json::to_text(value, &heap.borrow())
                                                {
                                                    outputs.insert(identifier.to_string(), text);
                                                    // Show value and confirmation in REPL
                                                    let value_str =
                                                        value.stringify_external(&heap.borrow());
                                                    println!(
                                                        "{}",
                                                        rl.as_ref()
                                                            .unwrap()
                                                            .helper()
                                                            .unwrap()
                                                            .highlight_result(&value_str)
                                                    );
                                                    println!("[output '{}' recorded]", identifier);
                                                }
                                            }
                                        }
                                        break;
                                    }
                                    _ => {}
                                }
                            }

                            // Check for errors in evaluation
                            if let Err(error) = result {
                                println!("[evaluation error] {}", error);
                            }
                        }
                        Rule::comment => {} // Ignore comments
                        _ => unreachable!("unexpected rule: {:?}", inner_pair.as_rule()),
                    }
                }
            }
            Rule::EOI => {}
            rule => unreachable!("unexpected rule: {:?}", rule),
        });

        // Input boundary: reclaim heap garbage between REPL entries. Recorded outputs are
        // already serialized, so the root bindings are the only values that must survive.
        heap.borrow_mut().compact_if_grown(&bindings, &mut []);

        // Reset for next input
        accumulated_input.clear();
        continuation = false;
    }
}
