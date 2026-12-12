use crate::Context;
use crate::parser::ast::{Expression, ProgramFlow, Scope, Statement};
use crate::runtime::expression::{evaluate_expression, value_to_bool};
use crate::runtime::value::Value;
use std::collections::HashMap;

#[derive(Debug)]
pub(crate) struct Environment {
    scopes: Vec<HashMap<String, Value>>,
}

impl Default for Environment {
    fn default() -> Self {
        Self::new()
    }
}

impl Environment {
    pub(crate) fn new() -> Self {
        Self {
            scopes: vec![HashMap::new()],
        }
    }

    pub(crate) fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }

    pub(crate) fn pop_scope(&mut self) {
        self.scopes.pop();
    }

    pub(crate) fn insert(&mut self, name: String, value: Value) {
        if let Some(current) = self.scopes.last_mut() {
            current.insert(name, value);
        } else {
            let mut scope = HashMap::new();
            scope.insert(name, value);
            self.scopes.push(scope);
        }
    }

    pub(crate) fn get(&self, name: &str) -> Option<&Value> {
        self.scopes.iter().rev().find_map(|scope| scope.get(name))
    }

    pub(crate) fn assign(&mut self, name: &str, value: Value) -> bool {
        for scope in self.scopes.iter_mut().rev() {
            if let Some(slot) = scope.get_mut(name) {
                *slot = value;
                return true;
            }
        }
        false
    }
}

#[derive(Debug, PartialEq)]
pub(crate) enum ScopeExecutionResult {
    /// Generated template
    Normal(String),
    /// Returned value
    Return(Option<Value>),
    Break,
    Continue,
}

async fn execute_child_scope<'a>(
    scope: &Scope<'a>,
    context: &Context<'a>,
    environment: &mut Environment,
) -> Result<ScopeExecutionResult, String> {
    environment.push_scope();
    let result = Box::pin(execute_scope(scope, context, environment)).await;
    environment.pop_scope();
    result
}

pub(crate) async fn execute_scope<'a>(
    scope: &Scope<'a>,
    context: &Context<'a>,
    environment: &mut Environment,
) -> Result<ScopeExecutionResult, String> {
    let mut accumulated_content = String::new();

    for flow in &scope.0 {
        match flow {
            ProgramFlow::Content(content) => accumulated_content.push_str(content),
            ProgramFlow::Statement(statement) => match statement {
                Statement::Let {
                    identifier,
                    expression,
                } => {
                    let value = evaluate_expression(expression, (context, environment)).await?;
                    environment.insert(identifier.name.to_string(), value);
                }
                Statement::Assign {
                    identifier,
                    expression,
                } => {
                    let value = evaluate_expression(expression, (context, environment)).await?;
                    if !environment.assign(identifier.name, value) {
                        if context.get(identifier.name).is_some() {
                            return Err(format!(
                                "Cannot assign to context variable: {}",
                                identifier.name
                            ));
                        }
                        return Err(format!(
                            "Cannot assign to undefined variable: {}",
                            identifier.name
                        ));
                    }
                }
                Statement::For {
                    identifier,
                    iterable,
                    body,
                } => {
                    let iterable_value =
                        evaluate_expression(iterable, (context, environment)).await?;
                    match iterable_value {
                        Value::Array(arr) => {
                            for item in arr {
                                environment.push_scope();
                                environment.insert(identifier.name.to_string(), item);
                                let result =
                                    Box::pin(execute_scope(body, context, environment)).await;
                                environment.pop_scope();
                                match result? {
                                    ScopeExecutionResult::Normal(content) => {
                                        accumulated_content.push_str(&content)
                                    }
                                    ScopeExecutionResult::Return(value) => {
                                        return Ok(ScopeExecutionResult::Return(value));
                                    }
                                    ScopeExecutionResult::Break => break,
                                    ScopeExecutionResult::Continue => continue,
                                }
                            }
                        }
                        _ => {
                            return Err(format!(
                                "for loops can only iterate over arrays, {iterable_value:?} is not an array"
                            ));
                        }
                    }
                }
                Statement::If {
                    condition,
                    then_block,
                    else_block,
                    else_if_blocks,
                } => {
                    match execute_if_statement(
                        condition,
                        then_block,
                        else_block,
                        else_if_blocks,
                        context,
                        environment,
                    )
                    .await?
                    {
                        ScopeExecutionResult::Normal(content) => {
                            accumulated_content.push_str(&content)
                        }
                        ScopeExecutionResult::Return(value) => {
                            return Ok(ScopeExecutionResult::Return(value));
                        }
                        ScopeExecutionResult::Break => return Ok(ScopeExecutionResult::Break),
                        ScopeExecutionResult::Continue => {
                            return Ok(ScopeExecutionResult::Continue);
                        }
                    }
                }
                Statement::Return(expression) => {
                    let value = match expression {
                        Some(expr) => {
                            Some(evaluate_expression(expr, (context, environment)).await?)
                        }
                        None => None,
                    };
                    return Ok(ScopeExecutionResult::Return(value));
                }
                Statement::Break => return Ok(ScopeExecutionResult::Break),
                Statement::Continue => return Ok(ScopeExecutionResult::Continue),
                Statement::Display(expression) => {
                    let value = evaluate_expression(expression, (context, environment)).await?;
                    accumulated_content.push_str(&format!("{}", value));
                }
            },
        }
    }

    Ok(ScopeExecutionResult::Normal(accumulated_content))
}

async fn execute_if_statement<'a>(
    condition: &Expression<'a>,
    then_block: &Scope<'a>,
    else_block: &Option<Scope<'a>>,
    else_if_blocks: &[(Expression<'a>, Scope<'a>)],
    context: &Context<'a>,
    environment: &mut Environment,
) -> Result<ScopeExecutionResult, String> {
    let condition_value = evaluate_expression(condition, (context, environment)).await?;
    if value_to_bool(condition_value) {
        execute_child_scope(then_block, context, environment).await
    } else {
        for (condition, block) in else_if_blocks {
            let else_if_condition_value =
                evaluate_expression(condition, (context, environment)).await?;
            if value_to_bool(else_if_condition_value) {
                return execute_child_scope(block, context, environment).await;
            }
        }

        if let Some(else_branch) = else_block {
            execute_child_scope(else_branch, context, environment).await
        } else {
            Ok(ScopeExecutionResult::Normal(String::new()))
        }
    }
}
