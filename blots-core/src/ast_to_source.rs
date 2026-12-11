use crate::ast::{BinaryOp, Expr, PostfixOp, RecordEntry, RecordKey, SpannedExpr, UnaryOp};
use crate::precedence::{Assoc, operator_info};
use crate::values::{LambdaArg, SerializableValue};
use indexmap::IndexMap;

/// Reserved words that cannot be used as unquoted identifiers
const RESERVED_WORDS: &[&str] = &[
    "if", "then", "else", "true", "false", "null", "and", "or", "not", "do", "return", "output",
];

/// Check if a string is a valid unquoted identifier in Blots.
/// Valid identifiers:
/// - Must start with ASCII letter or underscore
/// - Can contain ASCII letters, digits, or underscores
/// - Cannot be a reserved word
pub fn is_valid_identifier(s: &str) -> bool {
    if s.is_empty() {
        return false;
    }

    // Check if it's a reserved word
    if RESERVED_WORDS.contains(&s) {
        return false;
    }

    let mut chars = s.chars();

    // First character must be ASCII letter or underscore
    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() || c == '_' => {}
        _ => return false,
    }

    // Rest must be ASCII letters, digits, or underscores
    chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// Format a record key, adding quotes if necessary
pub fn format_record_key(key: &str) -> String {
    if is_valid_identifier(key) {
        key.to_string()
    } else {
        format!("\"{}\"", key.replace('\\', "\\\\").replace('"', "\\\""))
    }
}

pub fn expr_to_source(spanned_expr: &SpannedExpr) -> String {
    match &spanned_expr.node {
        Expr::Number(n) => {
            if n.fract() == 0.0 && n.abs() < 1e15 {
                format!("{:.0}", n)
            } else {
                n.to_string()
            }
        }
        Expr::String(s) => format!("\"{}\"", s.replace("\\", "\\\\").replace("\"", "\\\"")),
        Expr::Bool(b) => b.to_string(),
        Expr::Null => "null".to_string(),
        Expr::Identifier(name) => name.to_string(),
        // Slot-resolved references print as their original name.
        Expr::ParamSlot { name, .. } | Expr::CaptureSlot { name, .. } => name.to_string(),
        Expr::InputReference(field) => format!("#{}", field),
        Expr::BuiltIn(built_in) => built_in.name().to_string(),
        Expr::List(items) => {
            let items_str: Vec<String> = items.iter().map(|c| expr_to_source(&c.node)).collect();
            format!("[{}]", items_str.join(", "))
        }
        Expr::Record(entries) => {
            let entries_str: Vec<String> = entries
                .iter()
                .map(|c| record_entry_to_source(&c.node))
                .collect();
            format!("{{{}}}", entries_str.join(", "))
        }
        Expr::Lambda { args, body, .. } => {
            let args_str: Vec<String> = args.iter().map(lambda_arg_to_source).collect();
            let body_str = wrap_if(expr_to_source(body), needs_parens_in_lambda_body(body));
            format!("({}) => {}", args_str.join(", "), body_str)
        }
        Expr::Conditional {
            condition,
            then_expr,
            else_expr,
        } => format!(
            "if {} then {} else {}",
            expr_to_source(condition),
            expr_to_source(then_expr),
            expr_to_source(else_expr)
        ),
        Expr::DoBlock {
            statements,
            return_expr,
        } => {
            let mut result = "do {".to_string();
            for stmt in statements {
                // Leading comments
                for comment in &stmt.leading {
                    result.push_str(&format!("\n  {}", comment));
                }
                // Expression
                result.push_str(&format!("\n  {}", expr_to_source(&stmt.node)));
                // Trailing comment
                if let Some(trailing) = &stmt.trailing {
                    result.push_str(&format!("  {}", trailing));
                }
            }
            // Return expression with leading comments
            for comment in &return_expr.leading {
                result.push_str(&format!("\n  {}", comment));
            }
            result.push_str(&format!(
                "\n  return {}\n}}",
                expr_to_source(&return_expr.node)
            ));
            result
        }
        Expr::Assignment { ident, value } => format!("{} = {}", ident, expr_to_source(value)),
        Expr::Output { expr } => format!("output {}", expr_to_source(expr)),
        Expr::Call { func, args } => {
            let args_str: Vec<String> = args.iter().map(expr_to_source).collect();
            let func_str = wrap_if(expr_to_source(func), needs_parens_in_postfix(func));
            format!("{}({})", func_str, args_str.join(", "))
        }
        Expr::Access { expr, index } => {
            let target_str = wrap_if(expr_to_source(expr), needs_parens_in_postfix(expr));
            format!("{}[{}]", target_str, expr_to_source(index))
        }
        Expr::DotAccess { expr, field } => {
            let target_str = wrap_if(expr_to_source(expr), needs_parens_in_postfix(expr));
            format!("{}.{}", target_str, field)
        }
        Expr::BinaryOp { op, left, right } => {
            let op_str = binary_op_to_source(op);
            let left_str = wrap_if(expr_to_source(left), needs_parens_in_binop(op, left, true));
            let right_str = wrap_if(
                expr_to_source(right),
                needs_parens_in_binop(op, right, false),
            );
            format!("{} {} {}", left_str, op_str, right_str)
        }
        Expr::UnaryOp { op, expr } => {
            let op_str = unary_op_to_source(op);
            let inner_str = wrap_if(expr_to_source(expr), needs_parens_in_unary(expr));
            format!("{}{}", op_str, inner_str)
        }
        Expr::PostfixOp { op, expr } => {
            let op_str = postfix_op_to_source(op);
            let inner_str = wrap_if(expr_to_source(expr), needs_parens_in_postfix(expr));
            format!("{}{}", inner_str, op_str)
        }
        Expr::Spread(expr) => format!("...{}", expr_to_source(expr)),
    }
}

fn lambda_arg_to_source(arg: &LambdaArg) -> String {
    match arg {
        LambdaArg::Required(name) => name.to_string(),
        LambdaArg::Optional(name) => format!("{}?", name),
        LambdaArg::Rest(name) => format!("...{}", name),
    }
}

fn record_entry_to_source(entry: &RecordEntry) -> String {
    match &entry.key {
        RecordKey::Static(key) => format!(
            "{}: {}",
            format_record_key(key),
            expr_to_source(&entry.value)
        ),
        RecordKey::Dynamic(key_expr) => {
            format!(
                "[{}]: {}",
                expr_to_source(key_expr),
                expr_to_source(&entry.value)
            )
        }
        RecordKey::Shorthand(name) => name.clone(),
        RecordKey::Spread(expr) => expr_to_source(expr),
    }
}

fn binary_op_to_source(op: &BinaryOp) -> &'static str {
    match op {
        BinaryOp::Add => "+",
        BinaryOp::Subtract => "-",
        BinaryOp::Multiply => "*",
        BinaryOp::Divide => "/",
        BinaryOp::Modulo => "%",
        BinaryOp::Power => "^",
        BinaryOp::Equal => "==",
        BinaryOp::NotEqual => "!=",
        BinaryOp::Less => "<",
        BinaryOp::LessEq => "<=",
        BinaryOp::Greater => ">",
        BinaryOp::GreaterEq => ">=",
        BinaryOp::DotEqual => ".==",
        BinaryOp::DotNotEqual => ".!=",
        BinaryOp::DotLess => ".<",
        BinaryOp::DotLessEq => ".<=",
        BinaryOp::DotGreater => ".>",
        BinaryOp::DotGreaterEq => ".>=",
        BinaryOp::And => "&&",
        BinaryOp::NaturalAnd => "and",
        BinaryOp::Or => "||",
        BinaryOp::NaturalOr => "or",
        BinaryOp::Via => "via",
        BinaryOp::Into => "into",
        BinaryOp::Where => "where",
        BinaryOp::Coalesce => "??",
    }
}

fn wrap_if(text: String, parens: bool) -> String {
    if parens { format!("({text})") } else { text }
}

fn is_pipeline_op(op: &BinaryOp) -> bool {
    matches!(op, BinaryOp::Via | BinaryOp::Into | BinaryOp::Where)
}

/// Whether printing `expr` without parentheses leaves an open-ended form (`if`/`then`/`else`,
/// assignment, output, or lambda) whose tail would swallow a following `parent_op`.
fn ends_with_open_expr(expr: &SpannedExpr, parent_op: &BinaryOp) -> bool {
    match &expr.node {
        Expr::Conditional { .. } | Expr::Assignment { .. } | Expr::Output { .. } => true,
        Expr::Lambda { body, .. } => {
            !is_pipeline_op(parent_op)
                || (!needs_parens_in_lambda_body(body) && ends_with_open_expr(body, parent_op))
        }
        Expr::BinaryOp { op, right, .. } => {
            !needs_parens_in_binop(op, right, false) && ends_with_open_expr(right, parent_op)
        }
        Expr::UnaryOp { expr, .. } => {
            !needs_parens_in_unary(expr) && ends_with_open_expr(expr, parent_op)
        }
        _ => false,
    }
}

/// Check if a lambda body needs parentheses because `lambda_expression` ends before `via`,
/// `into`, and `where`.
pub(crate) fn needs_parens_in_lambda_body(body: &SpannedExpr) -> bool {
    match &body.node {
        Expr::BinaryOp { op, .. } if is_pipeline_op(op) => true,
        Expr::BinaryOp { op, left, right } => {
            (!needs_parens_in_binop(op, left, true) && needs_parens_in_lambda_body(left))
                || (!needs_parens_in_binop(op, right, false) && needs_parens_in_lambda_body(right))
        }
        Expr::UnaryOp { expr, .. } => {
            !needs_parens_in_unary(expr) && needs_parens_in_lambda_body(expr)
        }
        _ => false,
    }
}

/// Check if an operand needs parentheses inside a unary prefix expression.
pub(crate) fn needs_parens_in_unary(child_expr: &SpannedExpr) -> bool {
    matches!(
        child_expr.node,
        Expr::BinaryOp { .. } | Expr::Spread(_) | Expr::Output { .. }
    )
}

/// Check if a target expression needs parentheses before a postfix operator
/// (factorial, call, indexing, or dot access).
pub(crate) fn needs_parens_in_postfix(target_expr: &SpannedExpr) -> bool {
    match &target_expr.node {
        Expr::BinaryOp { .. }
        | Expr::UnaryOp { .. }
        | Expr::Conditional { .. }
        | Expr::Lambda { .. }
        | Expr::Assignment { .. }
        | Expr::Spread(_)
        | Expr::Output { .. } => true,
        Expr::Number(n) => n.is_sign_negative(),
        _ => false,
    }
}

/// Check if a child expression needs parentheses when used in a binary operation
pub fn needs_parens_in_binop(
    parent_op: &BinaryOp,
    child_expr: &SpannedExpr,
    is_left: bool,
) -> bool {
    if is_left && ends_with_open_expr(child_expr, parent_op) {
        return true;
    }

    match &child_expr.node {
        Expr::BinaryOp { op: child_op, .. } => {
            let (parent_prec, parent_assoc) = operator_info(parent_op);
            let (child_prec, _child_assoc) = operator_info(child_op);

            // Need parentheses if child has lower precedence
            if child_prec < parent_prec {
                return true;
            }

            // Preserve grouping when both operators share a precedence level
            if child_prec == parent_prec {
                return match parent_assoc {
                    Assoc::Left => !is_left,
                    Assoc::Right => is_left,
                };
            }

            false
        }
        _ => false,
    }
}

fn unary_op_to_source(op: &UnaryOp) -> &'static str {
    match op {
        UnaryOp::Negate => "-",
        UnaryOp::Not => "!",
        UnaryOp::Invert => "~",
    }
}

fn postfix_op_to_source(op: &PostfixOp) -> &'static str {
    match op {
        PostfixOp::Factorial => "!",
    }
}

/// Convert an expression to source code with inlined scope values
pub fn expr_to_source_with_scope(
    spanned_expr: &SpannedExpr,
    scope: &IndexMap<String, SerializableValue>,
) -> String {
    match &spanned_expr.node {
        // Slot-resolved references serialize by name exactly like plain identifiers: bound
        // captures get inlined, parameters are filtered out of the scope by the Lambda arm
        // below, and late-bound names stay symbolic.
        Expr::Identifier(name)
        | Expr::ParamSlot { name, .. }
        | Expr::CaptureSlot { name, .. } => {
            // If the identifier is in the scope, inline its value
            if let Some(value) = scope.get(name.as_str()) {
                serializable_value_to_source(value)
            } else {
                name.to_string()
            }
        }
        Expr::InputReference(field) => format!("#{}", field),
        // For all other expression types, recursively process with scope
        Expr::Number(n) => {
            if n.fract() == 0.0 && n.abs() < 1e15 {
                format!("{:.0}", n)
            } else {
                n.to_string()
            }
        }
        Expr::String(s) => format!("\"{}\"", s.replace("\\", "\\\\").replace("\"", "\\\"")),
        Expr::Bool(b) => b.to_string(),
        Expr::Null => "null".to_string(),
        Expr::BuiltIn(built_in) => built_in.name().to_string(),
        Expr::List(items) => {
            let items_str: Vec<String> = items
                .iter()
                .map(|c| expr_to_source_with_scope(&c.node, scope))
                .collect();
            format!("[{}]", items_str.join(", "))
        }
        Expr::Record(entries) => {
            let entries_str: Vec<String> = entries
                .iter()
                .map(|c| record_entry_to_source_with_scope(&c.node, scope))
                .collect();
            format!("{{{}}}", entries_str.join(", "))
        }
        Expr::Lambda { args, body, .. } => {
            let args_str: Vec<String> = args.iter().map(lambda_arg_to_source).collect();
            // Lambda bodies should not inline their own parameters
            // Filter out parameter names from the scope before processing the body
            let mut filtered_scope = scope.clone();
            for arg in args {
                filtered_scope.shift_remove(arg.get_name().as_str());
            }
            let body_str = wrap_if(
                expr_to_source_with_scope(body, &filtered_scope),
                needs_parens_in_lambda_body(body),
            );
            format!("({}) => {}", args_str.join(", "), body_str)
        }
        Expr::Conditional {
            condition,
            then_expr,
            else_expr,
        } => format!(
            "if {} then {} else {}",
            expr_to_source_with_scope(condition, scope),
            expr_to_source_with_scope(then_expr, scope),
            expr_to_source_with_scope(else_expr, scope)
        ),
        Expr::DoBlock {
            statements,
            return_expr,
        } => {
            let mut result = "do {".to_string();
            for stmt in statements {
                // Leading comments
                for comment in &stmt.leading {
                    result.push_str(&format!("\n  {}", comment));
                }
                // Expression
                result.push_str(&format!(
                    "\n  {}",
                    expr_to_source_with_scope(&stmt.node, scope)
                ));
                // Trailing comment
                if let Some(trailing) = &stmt.trailing {
                    result.push_str(&format!("  {}", trailing));
                }
            }
            // Return expression with leading comments
            for comment in &return_expr.leading {
                result.push_str(&format!("\n  {}", comment));
            }
            result.push_str(&format!(
                "\n  return {}",
                expr_to_source_with_scope(&return_expr.node, scope)
            ));
            result.push_str("\n}");
            result
        }
        Expr::BinaryOp { op, left, right } => {
            let op_str = binary_op_to_source(op);
            let left_str = wrap_if(
                expr_to_source_with_scope(left, scope),
                needs_parens_in_binop(op, left, true),
            );
            let right_str = wrap_if(
                expr_to_source_with_scope(right, scope),
                needs_parens_in_binop(op, right, false),
            );
            format!("{} {} {}", left_str, op_str, right_str)
        }
        Expr::UnaryOp { op, expr } => {
            let op_str = unary_op_to_source(op);
            let inner_str = wrap_if(
                expr_to_source_with_scope(expr, scope),
                needs_parens_in_unary(expr),
            );
            format!("{}{}", op_str, inner_str)
        }
        Expr::PostfixOp { op, expr } => {
            let op_str = postfix_op_to_source(op);
            let inner_str = wrap_if(
                expr_to_source_with_scope(expr, scope),
                needs_parens_in_postfix(expr),
            );
            format!("{}{}", inner_str, op_str)
        }
        Expr::Spread(expr) => format!("...{}", expr_to_source_with_scope(expr, scope)),
        Expr::Assignment { ident, value } => {
            format!("{} = {}", ident, expr_to_source_with_scope(value, scope))
        }
        Expr::Output { expr } => {
            format!("output {}", expr_to_source_with_scope(expr, scope))
        }
        Expr::Call { func, args } => {
            let args_str: Vec<String> = args
                .iter()
                .map(|e| expr_to_source_with_scope(e, scope))
                .collect();
            let func_str = wrap_if(
                expr_to_source_with_scope(func, scope),
                needs_parens_in_postfix(func),
            );
            format!("{}({})", func_str, args_str.join(", "))
        }
        Expr::Access { expr, index } => {
            let target_str = wrap_if(
                expr_to_source_with_scope(expr, scope),
                needs_parens_in_postfix(expr),
            );
            format!("{}[{}]", target_str, expr_to_source_with_scope(index, scope))
        }
        Expr::DotAccess { expr, field } => {
            let target_str = wrap_if(
                expr_to_source_with_scope(expr, scope),
                needs_parens_in_postfix(expr),
            );
            format!("{}.{}", target_str, field)
        }
    }
}

fn record_entry_to_source_with_scope(
    entry: &RecordEntry,
    scope: &IndexMap<String, SerializableValue>,
) -> String {
    match &entry.key {
        RecordKey::Static(key) => {
            format!(
                "{}: {}",
                format_record_key(key),
                expr_to_source_with_scope(&entry.value, scope)
            )
        }
        RecordKey::Dynamic(key_expr) => {
            format!(
                "[{}]: {}",
                expr_to_source_with_scope(key_expr, scope),
                expr_to_source_with_scope(&entry.value, scope)
            )
        }
        RecordKey::Shorthand(name) => {
            // For shorthand, check if the value is in scope
            // Note: shorthand keys are always valid identifiers (they come from variable names)
            if let Some(value) = scope.get(name) {
                format!("{}: {}", name, serializable_value_to_source(value))
            } else {
                name.clone()
            }
        }
        RecordKey::Spread(expr) => expr_to_source_with_scope(expr, scope),
    }
}

/// Convert a SerializableValue to its source representation
fn serializable_value_to_source(value: &SerializableValue) -> String {
    match value {
        SerializableValue::Number(n) => {
            if n.fract() == 0.0 && n.abs() < 1e15 {
                format!("{:.0}", n)
            } else {
                n.to_string()
            }
        }
        SerializableValue::Bool(b) => b.to_string(),
        SerializableValue::Null => "null".to_string(),
        SerializableValue::String(s) => {
            format!("\"{}\"", s.replace("\\", "\\\\").replace("\"", "\\\""))
        }
        SerializableValue::List(items) => {
            let items_str: Vec<String> = items.iter().map(serializable_value_to_source).collect();
            format!("[{}]", items_str.join(", "))
        }
        SerializableValue::Record(fields) => {
            let entries_str: Vec<String> = fields
                .iter()
                .map(|(k, v)| {
                    format!(
                        "{}: {}",
                        format_record_key(k),
                        serializable_value_to_source(v)
                    )
                })
                .collect();
            format!("{{{}}}", entries_str.join(", "))
        }
        SerializableValue::Lambda(lambda_def) => {
            let args_str: Vec<String> = lambda_def.args.iter().map(lambda_arg_to_source).collect();
            // Wrap in parentheses so it can be used in call expressions
            format!("(({}) => {})", args_str.join(", "), lambda_def.body)
        }
        SerializableValue::BuiltIn(name) => name.clone(),
    }
}
