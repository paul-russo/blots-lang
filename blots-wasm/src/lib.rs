use anyhow::Result;
use blots_core::{
    ast::{Expr, Spanned, SpannedExpr},
    ast_to_source::is_valid_identifier,
    environment::Environment,
    error::RuntimeError,
    expressions::{evaluate_statement, pairs_to_expr, pairs_to_expr_with_comments},
    fast_parser::{parse_program, parse_program_spanned, SpannedStatement, Statement},
    formatter::{format_expr, join_statements_with_spacing},
    functions::get_built_in_function_idents,
    heap::{Heap, CONSTANTS},
    intern::Symbol,
    parser::{get_pairs, get_tokens, Rule, Token},
    values::{SerializableValue, Value},
};
use indexmap::{IndexMap, IndexSet};
use pest::error::InputLocation;
use serde::{Deserialize, Serialize};
use std::{cell::RefCell, collections::HashMap, rc::Rc};
use string_offsets::StringOffsets;
use wasm_bindgen::prelude::*;

const WASM_MAX_MEMORY_BYTES: usize = 256 << 20; // 256 MiB
const WASM_MAX_STEPS: u64 = 50_000_000;

#[cfg(test)]
mod wasm_tests;

#[derive(Debug, Serialize, Deserialize)]
struct EvaluationResult {
    values: HashMap<String, SerializableValue>,
    bindings: HashMap<String, SerializableValue>,
    outputs: IndexSet<String>,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(untagged)]
enum EvaluateResponse {
    Success { result: EvaluationResult },
    Error { error: ErrorInfo },
}

#[derive(Debug, Serialize, Deserialize)]
struct ErrorInfo {
    message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    range: Option<ErrorRange>,
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(untagged)]
enum ErrorRange {
    Span { start: usize, end: usize },
    Pos { pos: usize },
}

/// Extract error range from pest parsing error, converting UTF-8 byte positions to UTF-16 offsets
fn extract_pest_error_range(
    error: &pest::error::Error<Rule>,
    offsets: &StringOffsets,
) -> Option<ErrorRange> {
    match &error.location {
        InputLocation::Pos(pos) => Some(ErrorRange::Pos {
            pos: offsets.utf8_to_utf16(*pos),
        }),
        InputLocation::Span((start, end)) => Some(ErrorRange::Span {
            start: offsets.utf8_to_utf16(*start),
            end: offsets.utf8_to_utf16(*end),
        }),
    }
}

/// Extract error range from RuntimeError, converting UTF-8 byte positions to UTF-16 offsets
fn extract_runtime_error_range(
    error: &RuntimeError,
    offsets: &StringOffsets,
) -> Option<ErrorRange> {
    error.span.as_ref().map(|span| {
        // Convert UTF-8 byte positions to UTF-16 offsets
        if span.end_byte != span.start_byte {
            ErrorRange::Span {
                start: offsets.utf8_to_utf16(span.start_byte),
                end: offsets.utf8_to_utf16(span.end_byte),
            }
        } else {
            // Single position
            ErrorRange::Pos {
                pos: offsets.utf8_to_utf16(span.start_byte),
            }
        }
    })
}

/// Evaluate one statement, record its value under `col_id`, and reclaim heap garbage.
fn eval_and_record_statement(
    ast: &SpannedExpr,
    col_id: String,
    source: &Rc<str>,
    heap: &Rc<RefCell<Heap>>,
    bindings: &Rc<Environment>,
    values: &mut HashMap<String, Value>,
) -> Result<(), RuntimeError> {
    // The values of the statements so far are serialized at the end, so
    // they are what this statement has to leave reachable, wherever a
    // compaction pass in the middle of it moves them.
    let mut held: Vec<&mut Value> = values.values_mut().collect();
    let value = evaluate_statement(
        ast,
        Rc::clone(heap),
        Rc::clone(bindings),
        Rc::clone(source),
        &mut held,
    )?;

    values.insert(col_id, value);

    // Statement boundary: reclaim heap garbage. Earlier statements' values are
    // still serialized at the end, so they count as roots and are rewritten in
    // place if compaction moves them.
    let mut extra_roots: Vec<&mut Value> = values.values_mut().collect();
    heap.borrow_mut()
        .compact_if_grown(bindings, &mut extra_roots);

    Ok(())
}

#[wasm_bindgen]
pub fn evaluate(expr: &str, inputs_js: JsValue) -> Result<JsValue, JsError> {
    // Parse inputs
    let inputs_given: IndexMap<String, SerializableValue> =
        match serde_wasm_bindgen::from_value(inputs_js) {
            Ok(v) => v,
            Err(e) => {
                let serializer = serde_wasm_bindgen::Serializer::json_compatible();
                return Ok(EvaluateResponse::Error {
                    error: ErrorInfo {
                        message: format!("Invalid inputs: {}", e),
                        range: None,
                    },
                }
                .serialize(&serializer)?);
            }
        };

    let heap = Rc::new(RefCell::new(Heap::new()));
    heap.borrow_mut()
        .set_max_memory(Some(WASM_MAX_MEMORY_BYTES));
    heap.borrow_mut().set_max_steps(Some(WASM_MAX_STEPS));

    let inputs = match inputs_given
        .into_iter()
        .map(|(key, value)| {
            value
                .to_value(&mut heap.borrow_mut())
                .map(|v| (key.clone(), v))
                .map_err(|e| RuntimeError::new(format!("Failed to convert input '{}': {}", key, e)))
        })
        .collect::<Result<IndexMap<String, _>, RuntimeError>>()
    {
        Ok(inputs) => inputs,
        Err(e) => {
            let serializer = serde_wasm_bindgen::Serializer::json_compatible();
            let offsets = StringOffsets::new(expr);
            return Ok(EvaluateResponse::Error {
                error: ErrorInfo {
                    message: e.message.clone(),
                    range: extract_runtime_error_range(&e, &offsets),
                },
            }
            .serialize(&serializer)?);
        }
    };

    let bindings = Rc::new(Environment::new());
    bindings.insert(
        Symbol::intern("inputs"),
        heap.borrow_mut().insert_record(inputs),
    );

    let source: Rc<str> = Rc::from(expr);
    let mut outputs = IndexSet::new();
    let mut values = HashMap::new();

    if let Some(statements) = parse_program_spanned(expr) {
        for SpannedStatement { statement, range } in statements {
            let ast = match statement {
                // Skip comments - they don't need to be evaluated
                Statement::Comment => continue,
                Statement::Expression(ast) => ast,
                Statement::Output { name, expr, .. } => {
                    outputs.insert(name.as_str().to_string());
                    expr
                }
            };

            let col_id = format!(
                "{}-{}__{}-{}",
                range.start_line, range.start_col, range.end_line, range.end_col
            );

            if let Err(e) =
                eval_and_record_statement(&ast, col_id, &source, &heap, &bindings, &mut values)
            {
                let serializer = serde_wasm_bindgen::Serializer::json_compatible();
                let offsets = StringOffsets::new(expr);
                return Ok(EvaluateResponse::Error {
                    error: ErrorInfo {
                        message: e.message.clone(),
                        range: extract_runtime_error_range(&e, &offsets),
                    },
                }
                .serialize(&serializer)?);
            }
        }
    } else {
        // Fall back to pest for syntax errors and grammar corners left to pest.
        let pairs = match get_pairs(expr) {
            Ok(pairs) => pairs,
            Err(e) => {
                let serializer = serde_wasm_bindgen::Serializer::json_compatible();
                let offsets = StringOffsets::new(expr);
                return Ok(EvaluateResponse::Error {
                    error: ErrorInfo {
                        message: format!("Parsing error: {}", e),
                        range: extract_pest_error_range(&e, &offsets),
                    },
                }
                .serialize(&serializer)?);
            }
        };

        for pair in pairs {
            match pair.as_rule() {
                Rule::statement => {
                    if let Some(inner_pair) = pair.into_inner().next() {
                        let rule = inner_pair.as_rule();

                        // Skip comments - they don't need to be evaluated
                        if rule == Rule::comment {
                            continue;
                        }

                        let start_line_col = inner_pair.as_span().start_pos().line_col();
                        let end_line_col = inner_pair.as_span().end_pos().line_col();

                        let inner_pairs = inner_pair.into_inner();

                        if rule == Rule::output_declaration {
                            let mut inner_pairs_clone = inner_pairs.clone();

                            let next_token = inner_pairs_clone.next().unwrap(); // Skip the output keyword.
                            let output_name = match next_token.as_rule() {
                                Rule::identifier => next_token.as_str().to_string(),
                                Rule::assignment => {
                                    let next_inner_token = next_token.into_inner().next().unwrap();
                                    match next_inner_token.as_rule() {
                                        Rule::identifier => next_inner_token.as_str().to_string(),
                                        _ => {
                                            unreachable!(
                                                "unexpected rule: {:?}",
                                                next_inner_token.as_rule()
                                            )
                                        }
                                    }
                                }
                                _ => unreachable!("unexpected rule: {:?}", next_token.as_rule()),
                            };

                            outputs.insert(output_name);
                        }

                        let col_id = format!(
                            "{}-{}__{}-{}",
                            start_line_col.0, start_line_col.1, end_line_col.0, end_line_col.1
                        );

                        let result = pairs_to_expr(inner_pairs)
                            .map_err(RuntimeError::from)
                            .and_then(|ast| {
                                eval_and_record_statement(
                                    &ast,
                                    col_id,
                                    &source,
                                    &heap,
                                    &bindings,
                                    &mut values,
                                )
                            });

                        if let Err(e) = result {
                            let serializer = serde_wasm_bindgen::Serializer::json_compatible();
                            let offsets = StringOffsets::new(expr);
                            return Ok(EvaluateResponse::Error {
                                error: ErrorInfo {
                                    message: e.message.clone(),
                                    range: extract_runtime_error_range(&e, &offsets),
                                },
                            }
                            .serialize(&serializer)?);
                        }
                    }
                }
                Rule::EOI => {}
                rule => unreachable!("unexpected rule: {:?}", rule),
            }
        }
    }

    let values_serializable = values
        .iter()
        .map(|(k, v)| {
            v.to_serializable_value(&heap.borrow())
                .map(|sv| (k.clone(), sv))
                .map_err(|e| RuntimeError::new(format!("Serialization error for '{}': {}", k, e)))
        })
        .collect::<Result<HashMap<String, _>, RuntimeError>>();

    let values_serializable = match values_serializable {
        Ok(v) => v,
        Err(e) => {
            let serializer = serde_wasm_bindgen::Serializer::json_compatible();
            let offsets = StringOffsets::new(expr);
            return Ok(EvaluateResponse::Error {
                error: ErrorInfo {
                    message: e.message.clone(),
                    range: extract_runtime_error_range(&e, &offsets),
                },
            }
            .serialize(&serializer)?);
        }
    };

    let bindings_serializable = bindings
        .iter()
        .map(|(k, v)| {
            v.to_serializable_value(&heap.borrow())
                .map(|sv| (k.to_string(), sv))
                .map_err(|e| {
                    RuntimeError::new(format!("Serialization error for binding '{}': {}", k, e))
                })
        })
        .collect::<Result<HashMap<String, _>, RuntimeError>>();

    let bindings_serializable = match bindings_serializable {
        Ok(v) => v,
        Err(e) => {
            let serializer = serde_wasm_bindgen::Serializer::json_compatible();
            let offsets = StringOffsets::new(expr);
            return Ok(EvaluateResponse::Error {
                error: ErrorInfo {
                    message: e.message.clone(),
                    range: extract_runtime_error_range(&e, &offsets),
                },
            }
            .serialize(&serializer)?);
        }
    };

    // Use json_compatible serializer to ensure Records are serialized as JSON objects
    // instead of JavaScript Maps
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(EvaluateResponse::Success {
        result: EvaluationResult {
            values: values_serializable,
            bindings: bindings_serializable,
            outputs,
        },
    }
    .serialize(&serializer)?)
}

#[derive(Debug, Serialize, Deserialize)]
enum SerialToken {
    Start { rule: String, pos: usize },
    End { rule: String, pos: usize },
}

#[wasm_bindgen]
pub fn tokenize(input: &str) -> Result<JsValue, JsError> {
    let input = input.to_string();
    let tokens = get_tokens(&input)?;

    let tokens: Vec<SerialToken> = tokens
        .iter()
        .map(|token| match token {
            Token::Start { rule, pos } => SerialToken::Start {
                rule: format!("{:?}", rule),
                pos: pos.pos(),
            },
            Token::End { rule, pos } => SerialToken::End {
                rule: format!("{:?}", rule),
                pos: pos.pos(),
            },
        })
        .collect();

    // Use json_compatible serializer for consistency
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(tokens.serialize(&serializer)?)
}

#[wasm_bindgen]
pub fn get_built_in_function_names() -> Result<JsValue, JsError> {
    // Use json_compatible serializer for consistency
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(get_built_in_function_idents().serialize(&serializer)?)
}

#[wasm_bindgen]
pub fn get_constants() -> Result<JsValue, JsError> {
    let mut map = HashMap::new();
    let constants = SerializableValue::Record(
        CONSTANTS
            .clone()
            .into_iter()
            .map(|(k, v)| (k, v.into()))
            .collect(),
    );

    map.insert(String::from("constants"), constants);

    // Use json_compatible serializer to ensure Records are serialized as JSON objects
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(map.serialize(&serializer)?)
}

#[derive(Debug, Serialize, Deserialize)]
#[serde(untagged)]
enum ExpressionResult {
    Value { value: SerializableValue },
    Error { error: String },
}

#[wasm_bindgen]
pub fn evaluate_inline_expressions(
    expressions_js: JsValue,
    inputs_js: JsValue,
) -> Result<JsValue, JsError> {
    let expressions: Vec<String> = serde_wasm_bindgen::from_value(expressions_js)?;
    let inputs_given: IndexMap<String, SerializableValue> =
        serde_wasm_bindgen::from_value(inputs_js)?;

    let mut results = Vec::new();

    for expr in expressions {
        let result = evaluate_single_inline_expression(&expr, &inputs_given);
        results.push(result);
    }

    // Use json_compatible serializer to ensure Records are serialized as JSON objects
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(results.serialize(&serializer)?)
}

fn eval_inline_ast(
    ast: &SpannedExpr,
    expr: &str,
    heap: Rc<RefCell<Heap>>,
    bindings: Rc<Environment>,
) -> ExpressionResult {
    match evaluate_statement(ast, Rc::clone(&heap), bindings, expr.into(), &mut []) {
        Ok(value) => match value.to_serializable_value(&heap.borrow()) {
            Ok(serializable) => ExpressionResult::Value {
                value: serializable,
            },
            Err(e) => ExpressionResult::Error {
                error: format!("Serialization error: {}", e),
            },
        },
        Err(e) => ExpressionResult::Error {
            error: format!("Evaluation error: {}", e),
        },
    }
}

fn evaluate_single_inline_expression(
    expr: &str,
    inputs_given: &IndexMap<String, SerializableValue>,
) -> ExpressionResult {
    let heap = Rc::new(RefCell::new(Heap::new()));
    heap.borrow_mut()
        .set_max_memory(Some(WASM_MAX_MEMORY_BYTES));
    heap.borrow_mut().set_max_steps(Some(WASM_MAX_STEPS));

    // Convert inputs to Values
    let mut inputs = IndexMap::with_capacity(inputs_given.len());

    for (key, value) in inputs_given {
        match value.to_value(&mut heap.borrow_mut()) {
            Ok(v) => {
                inputs.insert(key.clone(), v);
            }
            Err(e) => {
                return ExpressionResult::Error {
                    error: format!("Failed to convert input '{}': {}", key, e),
                };
            }
        }
    }

    let bindings = Rc::new(Environment::new());

    // Add inputs record
    bindings.insert(
        Symbol::intern("inputs"),
        heap.borrow_mut().insert_record(inputs.clone()),
    );

    // Inject valid identifier input values directly into bindings for inline access,
    // without shadowing `inputs` or interning arbitrary non-identifier strings.
    for (key, value) in inputs {
        if key != "inputs" && is_valid_identifier(&key) {
            bindings.insert(Symbol::intern(&key), value);
        }
    }

    if let Some(statements) = parse_program(expr) {
        for statement in statements {
            match statement {
                Statement::Comment => continue,
                Statement::Expression(ast) | Statement::Output { expr: ast, .. } => {
                    return eval_inline_ast(&ast, expr, heap, bindings);
                }
            }
        }

        return ExpressionResult::Error {
            error: "No expression found".to_string(),
        };
    }

    // Fall back to pest for syntax errors and grammar corners left to pest.
    let pairs = match get_pairs(expr) {
        Ok(pairs) => pairs,
        Err(e) => {
            return ExpressionResult::Error {
                error: format!("Parsing error: {}", e),
            };
        }
    };

    // Find and evaluate the first non-comment statement/expression
    for pair in pairs {
        match pair.as_rule() {
            Rule::statement => {
                if let Some(inner_pair) = pair.into_inner().next() {
                    if inner_pair.as_rule() == Rule::comment {
                        continue;
                    }

                    let ast = match pairs_to_expr(inner_pair.into_inner()) {
                        Ok(ast) => ast,
                        Err(e) => {
                            return ExpressionResult::Error {
                                error: format!("Evaluation error: {}", e),
                            };
                        }
                    };

                    return eval_inline_ast(&ast, expr, heap, bindings);
                }
            }
            Rule::EOI => continue,
            _ => continue,
        }
    }

    ExpressionResult::Error {
        error: "No expression found".to_string(),
    }
}

#[wasm_bindgen]
pub fn format_blots(source: &str, max_columns: Option<usize>) -> Result<JsValue, JsError> {
    // Parse the source code to AST
    let pairs = get_pairs(source).map_err(|e| JsError::new(&format!("Parsing error: {}", e)))?;

    // Format all statements (expressions and comments)
    let mut formatted_statements = Vec::new();

    for pair in pairs {
        if pair.as_rule() == Rule::statement {
            let start_line = pair.as_span().start_pos().line_col().0;
            let end_line = pair.as_span().end_pos().line_col().0;
            let mut inner_pairs = pair.into_inner();

            if let Some(first_pair) = inner_pairs.next() {
                let formatted = match first_pair.as_rule() {
                    Rule::comment => {
                        // Standalone comment
                        first_pair.as_str().to_string()
                    }
                    Rule::output_declaration => {
                        // Output declaration - wrap in Output expression
                        let inner_expr = pairs_to_expr_with_comments(first_pair.into_inner())
                            .map_err(|e| JsError::new(&format!("AST conversion error: {}", e)))?;
                        let output_expr = Spanned::dummy(Expr::Output {
                            expr: Box::new(inner_expr),
                        });
                        format_expr(&output_expr, max_columns)
                    }
                    _ => {
                        // Format as expression
                        let expr = pairs_to_expr_with_comments(first_pair.into_inner())
                            .map_err(|e| JsError::new(&format!("AST conversion error: {}", e)))?;
                        format_expr(&expr, max_columns)
                    }
                };

                // Check for end-of-line comment (second element in statement)
                let final_formatted = if let Some(eol_comment) = inner_pairs.next() {
                    if eol_comment.as_rule() == Rule::comment {
                        format!("{}  {}", formatted, eol_comment.as_str())
                    } else {
                        formatted
                    }
                } else {
                    formatted
                };

                formatted_statements.push((final_formatted, start_line, end_line));
            }
        }
    }

    if formatted_statements.is_empty() {
        return Err(JsError::new("No statements found in source"));
    }

    // Join all formatted statements with appropriate spacing (preserving up to 1 empty line)
    let result = join_statements_with_spacing(&formatted_statements);

    // Return the formatted string
    let serializer = serde_wasm_bindgen::Serializer::json_compatible();
    Ok(result.serialize(&serializer)?)
}
