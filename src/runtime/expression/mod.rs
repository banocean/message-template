mod binary;

use crate::Context;
use crate::ast::FunctionCall;
use crate::parser::ast::{
    Expression, Identifier, IndexExpression, Literal, MemberAccessExpression, UnaryExpression,
    UnaryOperator,
};
use crate::runtime::expression::binary::evaluate_binary;
use crate::runtime::scope::Environment;
use crate::runtime::value::Value;
use crate::utils::camel_to_snake;

pub type Data<'a> = (&'a Context<'a>, &'a Environment);

fn literal_to_value(literal: &Literal) -> Value {
    match literal {
        Literal::String(s) => Value::String(s.to_string()),
        Literal::Integer(i) => Value::Integer(*i),
        Literal::Float(f) => Value::Float(*f),
        Literal::Bool(b) => Value::Bool(*b),
    }
}

fn get_variable(identifier: &Identifier, (context, environment): Data) -> Option<Value> {
    environment
        .get(identifier.name)
        .or_else(|| context.get(identifier.name))
        .cloned()
}

async fn access_object_member<'a>(
    member_access_expression: &MemberAccessExpression<'a>,
    data: Data<'a>,
) -> Result<Value, String> {
    let base_value = Box::pin(evaluate_expression(&member_access_expression.base, data)).await?;
    let name = member_access_expression.member.name;
    match base_value {
        Value::Object(obj) => obj
            .get(name)
            .or_else(|| camel_to_snake(name).and_then(|snake| obj.get(snake.as_str())))
            .cloned()
            .ok_or_else(|| format!("There is no property named '{}'", name)),
        _ => Err("You can only access properties of objects".to_string()),
    }
}

async fn index_array<'a>(
    index_expression: &IndexExpression<'a>,
    data: Data<'a>,
) -> Result<Value, String> {
    let base_value = Box::pin(evaluate_expression(&index_expression.base, data)).await?;
    let index_value = Box::pin(evaluate_expression(&index_expression.index, data)).await?;

    match (base_value, index_value) {
        (Value::Array(arr), Value::Integer(index)) => {
            if index >= 0 && index < arr.len() as i64 {
                Ok(arr[index as usize].clone())
            } else {
                Err(format!(
                    "Index {} out of bounds for array of length {}",
                    index,
                    arr.len()
                ))
            }
        }
        _ => Err("Invalid operands for index access".to_string()),
    }
}

pub fn value_to_bool(value: Value) -> bool {
    match value {
        Value::Bool(b) => b,
        Value::Null => false,
        Value::Integer(i) => i != 0,
        Value::Float(f) => f != 0.0,
        _ => true,
    }
}

async fn evaluate_unary<'a>(
    unary_expression: &UnaryExpression<'a>,
    data: Data<'a>,
) -> Result<Value, String> {
    let value = Box::pin(evaluate_expression(&unary_expression.expression, data)).await?;
    Ok(match unary_expression.operator {
        UnaryOperator::Not => Value::Bool(!value_to_bool(value)),
        UnaryOperator::Negative => match value {
            Value::Integer(i) => Value::Integer(-i),
            Value::Float(f) => Value::Float(-f),
            _ => return Err("You can only use - operator on numbers".to_string()),
        },
    })
}

async fn evaluate_function_call<'a>(
    function_call: &FunctionCall<'a>,
    data: Data<'a>,
) -> Result<Value, String> {
    let mut arguments_values = Vec::new();
    for argument in &function_call.arguments {
        arguments_values.push(Box::pin(evaluate_expression(argument, data)).await?)
    }

    let (context, _) = data;
    context
        .call(function_call.function_name.name, arguments_values)
        .await
}

pub async fn evaluate_expression<'a>(
    expression: &Expression<'a>,
    data: Data<'a>,
) -> Result<Value, String> {
    Ok(match expression {
        Expression::Identifier(identifier) => get_variable(identifier, data)
            .ok_or(format!("Undefined variable: {}", identifier.name))?,
        Expression::Literal(literal) => literal_to_value(literal),
        Expression::Binary(bin_expr) => evaluate_binary(bin_expr, data).await?,
        Expression::Unary(unary_expr) => evaluate_unary(unary_expr, data).await?,
        Expression::FunctionCall(function_call) => {
            evaluate_function_call(function_call, data).await?
        }
        Expression::Index(index_expr) => index_array(index_expr, data).await?,
        Expression::MemberAccess(member_expr) => access_object_member(member_expr, data).await?,
    })
}
