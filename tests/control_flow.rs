use message_template::*;

#[tokio::test]
async fn test_e2e_if_else_statement() {
    let template = "{{ if score >= 80 }}PASS{{ else }}FAIL{{ end }}";

    let mut ctx1 = Context::new();
    ctx1.insert_value("score", Value::Integer(85));
    assert_eq!(run_as_text(template, Some(&ctx1)).await, "PASS");

    let mut ctx2 = Context::new();
    ctx2.insert_value("score", Value::Integer(70));
    assert_eq!(run_as_text(template, Some(&ctx2)).await, "FAIL");
}

#[tokio::test]
async fn test_e2e_if_else_if_statement() {
    let template = r#"
{{ if score >= 90 }}
Grade A
{{ else if score >= 80 }}
Grade B
{{ else if score >= 70 }}
Grade C
{{ else }}
Grade F
{{ end }}
"#
    .trim();

    let mut ctx = Context::new();
    ctx.insert_value("score", Value::Integer(85));
    let result = run_as_text(template, Some(&ctx)).await;
    assert!(result.contains("Grade B"));
}

#[tokio::test]
async fn test_e2e_for_loop() {
    let items = Value::Array(vec![
        Value::String("Apple".to_string()),
        Value::String("Banana".to_string()),
        Value::String("Cherry".to_string()),
    ]);

    let mut context = Context::new();
    context.insert_value("items", items);

    let template = "{{ for item in items }}{{ item }}, {{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "Apple, Banana, Cherry, ");
}

#[tokio::test]
async fn test_e2e_for_loop_with_break() {
    let numbers = Value::Array(vec![
        Value::Integer(1),
        Value::Integer(2),
        Value::Integer(3),
        Value::Integer(4),
        Value::Integer(5),
    ]);

    let mut context = Context::new();
    context.insert_value("numbers", numbers);

    let template = "{{ for n in numbers }}{{ if n > 3 }}{{ break }}{{ end }}{{ n }}{{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "123");
}

#[tokio::test]
async fn test_e2e_for_loop_with_continue() {
    let numbers = Value::Array(vec![
        Value::Integer(1),
        Value::Integer(2),
        Value::Integer(3),
        Value::Integer(4),
        Value::Integer(5),
    ]);

    let mut context = Context::new();
    context.insert_value("numbers", numbers);

    let template =
        "{{ for n in numbers }}{{ if n % 2 == 0 }}{{ continue }}{{ end }}{{ n }}{{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "135");
}

#[tokio::test]
async fn test_e2e_nested_for_loops() {
    let outer = Value::Array(vec![Value::Integer(1), Value::Integer(2)]);
    let inner = Value::Array(vec![
        Value::String("a".to_string()),
        Value::String("b".to_string()),
    ]);

    let mut context = Context::new();
    context.insert_value("outer", outer);
    context.insert_value("inner", inner);

    let template = "{{ for i in outer }}{{ for j in inner }}[ {{ i }}{{ j }} ]{{ end }}{{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "[ 1a ][ 1b ][ 2a ][ 2b ]");
}

#[tokio::test]
async fn test_e2e_return_value() {
    let mut context = Context::new();
    context.insert_value("a", Value::Integer(7));
    context.insert_value("b", Value::Integer(6));

    let template = "{{ return a * b }}";
    let result = run(template, Some(&context)).await.unwrap();
    assert_eq!(result, ExecutionResult::Value(Value::Integer(42)));
}

#[tokio::test]
async fn test_e2e_return_early() {
    let template = "Header\n{{ return \"stop here\" }}\nFooter";
    let result = run(template, None).await.unwrap();
    assert_eq!(
        result,
        ExecutionResult::Value(Value::String("stop here".to_string()))
    );
}

#[tokio::test]
async fn test_e2e_for_loop_non_array_error() {
    let mut context = Context::new();
    context.insert_value("notarray", Value::Integer(123));

    let template = "{{ for item in notarray }}{{ item }}{{ end }}";
    let result = run(template, Some(&context)).await;
    assert!(result.is_err());
    assert!(result.unwrap_err().contains("can only iterate over arrays"));
}

#[tokio::test]
async fn test_e2e_for_loop_variable_in_if_else_if_else() {
    let leaderboard = Value::Array(vec![
        Value::Object(std::collections::HashMap::from([
            ("place".to_string(), Value::Integer(1)),
            ("score".to_string(), Value::Integer(100)),
        ])),
        Value::Object(std::collections::HashMap::from([
            ("place".to_string(), Value::Integer(2)),
            ("score".to_string(), Value::Integer(80)),
        ])),
        Value::Object(std::collections::HashMap::from([
            ("place".to_string(), Value::Integer(3)),
            ("score".to_string(), Value::Integer(60)),
        ])),
    ]);

    let mut context = Context::new();
    context.insert_value("leaderboard", leaderboard);
    context.insert_value("userPosition", Value::Integer(2));

    let template = "{{ for rank in leaderboard }}{{ if rank.place < userPosition }}above:{{ rank.score }}; {{ else if rank.place == userPosition }}user:{{ rank.score }}; {{ else }}below:{{ rank.score }}; {{ end }}{{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "above:100; user:80; below:60; ");
}

#[tokio::test]
async fn test_e2e_outer_let_in_nested_if_and_for() {
    let mut context = Context::new();
    context.insert_value(
        "rows",
        Value::Array(vec![Value::Integer(1), Value::Integer(2)]),
    );
    context.insert_value(
        "cols",
        Value::Array(vec![
            Value::String("a".to_string()),
            Value::String("b".to_string()),
        ]),
    );

    let template = "{{ let prefix = \"P\" }}{{ if true }}{{ for r in rows }}{{ if r == 1 }}{{ for c in cols }}{{ prefix }}--{{ r }}{{ c }}; {{ end }}{{ else }}{{ for c in cols }}{{ prefix }}++{{ r }}{{ c }}; {{ end }}{{ end }}{{ end }}{{ end }}";
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(result, "P--1a; P--1b; P++2a; P++2b; ");
}

#[tokio::test]
async fn test_e2e_shadowing_outer_let_and_context_without_leaking() {
    let mut context = Context::new();
    context.insert_value("x", Value::String("ctx_x".to_string()));
    context.insert_value("y", Value::String("ctx_y".to_string()));
    context.insert_value(
        "items",
        Value::Array(vec![
            Value::String("iter1".to_string()),
            Value::String("iter2".to_string()),
        ]),
    );

    let template = concat!(
        "{{ let x = \"outer_x\" }}",
        "{{ x }}, {{ y }} | ",
        "{{ if true }}{{ let x = \"if_x\" }}{{ let y = \"if_y\" }}{{ x }}, {{ y }}{{ end }} | ",
        "{{ if false }}{{ else if true }}{{ let x = \"elif_x\" }}{{ let y = \"elif_y\" }}{{ x }}, {{ y }}{{ end }} | ",
        "{{ if false }}{{ else }}{{ let x = \"else_x\" }}{{ let y = \"else_y\" }}{{ x }}, {{ y }}{{ end }} | ",
        "{{ for x in items }}{{ for y in items }}{{ x }}::{{ y }}; {{ end }}{{ end }} | ",
        "{{ x }}, {{ y }}"
    );
    let result = run_as_text(template, Some(&context)).await;
    assert_eq!(
        result,
        "outer_x, ctx_y | if_x, if_y | elif_x, elif_y | else_x, else_y | iter1::iter1; iter1::iter2; iter2::iter1; iter2::iter2;  | outer_x, ctx_y"
    );

    let leaked_if = run("{{ if true }}{{ let inner = 1 }}{{ end }}{{ inner }}", None).await;
    assert!(leaked_if.is_err());
    assert!(leaked_if.unwrap_err().contains("Undefined variable: inner"));

    let leaked_else_if = run(
        "{{ if false }}{{ else if true }}{{ let inner = 1 }}{{ end }}{{ inner }}",
        None,
    )
    .await;
    assert!(leaked_else_if.is_err());
    assert!(
        leaked_else_if
            .unwrap_err()
            .contains("Undefined variable: inner")
    );

    let leaked_else = run(
        "{{ if false }}{{ else }}{{ let inner = 1 }}{{ end }}{{ inner }}",
        None,
    )
    .await;
    assert!(leaked_else.is_err());
    assert!(
        leaked_else
            .unwrap_err()
            .contains("Undefined variable: inner")
    );

    let leaked_for = run(
        "{{ for item in items }}{{ let inner = item }}{{ end }}{{ inner }}",
        Some(&context),
    )
    .await;
    assert!(leaked_for.is_err());
    assert!(
        leaked_for
            .unwrap_err()
            .contains("Undefined variable: inner")
    );

    let leaked_for_var = run(
        "{{ for item in items }}{{ item }}{{ end }}{{ item }}",
        Some(&context),
    )
    .await;
    assert!(leaked_for_var.is_err());
    assert!(
        leaked_for_var
            .unwrap_err()
            .contains("Undefined variable: item")
    );
}

#[tokio::test]
async fn test_e2e_else_if_truthy_falsy_conditions() {
    let mut context = Context::new();
    context.insert_value("nullVal", Value::Null);
    context.insert_value("zeroInt", Value::Integer(0));
    context.insert_value("zeroFloat", Value::Float(0.0));
    context.insert_value("nonzeroInt", Value::Integer(42));
    context.insert_value("nonzeroFloat", Value::Float(1.5));
    context.insert_value("text", Value::String("hello".to_string()));

    let template1 = "{{ if false }}if{{ else if nullVal }}null{{ else if zeroInt }}zeroi{{ else if zeroFloat }}zerof{{ else if text }}str:{{ text }}{{ else }}else{{ end }}";
    assert_eq!(run_as_text(template1, Some(&context)).await, "str:hello");

    let template2 =
        "{{ if nullVal }}if{{ else if nonzeroInt }}int:{{ nonzeroInt }}{{ else }}else{{ end }}";
    assert_eq!(run_as_text(template2, Some(&context)).await, "int:42");

    let template3 = "{{ if zeroInt }}if{{ else if nonzeroFloat }}float:{{ nonzeroFloat }}{{ else }}else{{ end }}";
    assert_eq!(run_as_text(template3, Some(&context)).await, "float:1.5");

    let template4 = "{{ if zeroInt }}if{{ else if nullVal }}null{{ else if zeroFloat }}zerof{{ else }}fallback{{ end }}";
    assert_eq!(run_as_text(template4, Some(&context)).await, "fallback");
}

#[tokio::test]
async fn test_e2e_scope_unwinds_on_early_exit_and_error() {
    let mut context = Context::new();
    context.insert_value(
        "items",
        Value::Array(vec![Value::Integer(1), Value::Integer(2)]),
    );

    let break_shadow = "{{ let a = \"outer\" }}{{ for i in items }}{{ if true }}{{ let a = i }}{{ break }}{{ end }}{{ end }}{{ a }}";
    assert_eq!(run_as_text(break_shadow, Some(&context)).await, "outer");

    let break_leak = run(
        "{{ for i in items }}{{ if true }}{{ let a = i }}{{ break }}{{ end }}{{ end }}{{ a }}",
        Some(&context),
    )
    .await;
    assert!(break_leak.is_err());
    assert!(break_leak.unwrap_err().contains("Undefined variable: a"));

    let continue_shadow = "{{ let a = \"outer\" }}{{ for i in items }}{{ if i == 1 }}{{ let a = \"inner\" }}{{ continue }}{{ end }}{{ a }}::{{ i }}{{ end }} | {{ a }}";
    assert_eq!(
        run_as_text(continue_shadow, Some(&context)).await,
        "outer::2 | outer"
    );

    let continue_leak = run(
        "{{ for i in items }}{{ if i == 1 }}{{ let a = \"inner\" }}{{ continue }}{{ end }}{{ a }}{{ end }}",
        Some(&context),
    )
    .await;
    assert!(continue_leak.is_err());
    assert!(continue_leak.unwrap_err().contains("Undefined variable: a"));

    let return_inner = run(
        "{{ if true }}{{ let a = 1 }}{{ return a }}{{ end }}",
        Some(&context),
    )
    .await
    .unwrap();
    assert_eq!(return_inner, ExecutionResult::Value(Value::Integer(1)));

    let err_if = run(
        "{{ if true }}{{ let a = 1 }}{{ missingVar }}{{ end }}",
        Some(&context),
    )
    .await;
    assert!(err_if.is_err());
    assert!(
        err_if
            .unwrap_err()
            .contains("Undefined variable: missingVar")
    );

    let err_for = run(
        "{{ for i in items }}{{ let a = i }}{{ missingVar }}{{ end }}",
        Some(&context),
    )
    .await;
    assert!(err_for.is_err());
    assert!(
        err_for
            .unwrap_err()
            .contains("Undefined variable: missingVar")
    );
}

#[tokio::test]
async fn test_e2e_assign_outer_variable_from_nested_scopes() {
    let mut context = Context::new();
    context.insert_value(
        "numbers",
        Value::Array(vec![
            Value::Integer(1),
            Value::Integer(2),
            Value::Integer(3),
            Value::Integer(4),
        ]),
    );

    let loop_sum = "{{ let sum = 0 }}{{ for n in numbers }}{{ sum = sum + n }}{{ end }}{{ sum }}";
    assert_eq!(run_as_text(loop_sum, Some(&context)).await, "10");

    let if_assign =
        "{{ let status = \"init\" }}{{ if true }}{{ status = \"updated\" }}{{ end }}{{ status }}";
    assert_eq!(run_as_text(if_assign, None).await, "updated");

    let shadowed_assign =
        "{{ let x = 1 }}{{ if true }}{{ let x = 2 }}{{ x = 3 }}{{ x }} | {{ end }}{{ x }}";
    assert_eq!(run_as_text(shadowed_assign, None).await, "3 | 1");

    let out_of_scope = run(
        "{{ if true }}{{ let inner = 1 }}{{ end }}{{ inner = 2 }}",
        None,
    )
    .await;
    assert!(out_of_scope.is_err());
    assert_eq!(
        out_of_scope.unwrap_err(),
        "Cannot assign to undefined variable: inner"
    );

    let context_in_loop = run(
        "{{ for n in numbers }}{{ numbers = n }}{{ end }}",
        Some(&context),
    )
    .await;
    assert!(context_in_loop.is_err());
    assert_eq!(
        context_in_loop.unwrap_err(),
        "Cannot assign to context variable: numbers"
    );
}
