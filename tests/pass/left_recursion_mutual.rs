// Mutually left-recursive rules, both with `#[cache_left_rec]` (issue #359).

#[derive(Clone, PartialEq, Debug)]
pub enum Expr {
    FunctionCall {
        callee: Box<Expr>,
        arguments: Vec<Expr>,
    },
    Identifier(String),
}

peg::parser!( grammar test() for &str {
    pub rule identifier() -> Expr = i:$(['a'..='z']+) {
        Expr::Identifier(i.to_string())
    }

    #[cache_left_rec]
    pub rule expression() -> Expr = exp:(function_call() / identifier()) {
        exp
    }

    rule lparen() = "("
    rule rparen() = ")"

    #[cache_left_rec]
    pub rule function_call() -> Expr = callee:expression() lparen() arg:(expression() ** ",") rparen() {
        Expr::FunctionCall { callee: Box::new(callee), arguments: arg }
    }
});

fn ident(s: &str) -> Expr {
    Expr::Identifier(s.to_string())
}

fn call(callee: Expr, arguments: Vec<Expr>) -> Expr {
    Expr::FunctionCall {
        callee: Box::new(callee),
        arguments,
    }
}

#[test]
fn main() {
    let abc_call = call(ident("abc"), vec![]);
    assert_eq!(test::function_call("abc()"), Ok(abc_call.clone()));
    assert_eq!(test::expression("abc()"), Ok(abc_call.clone()));

    assert_eq!(test::expression("abc"), Ok(ident("abc")));
    assert!(test::function_call("abc").is_err());

    let nested = call(abc_call, vec![]);
    assert_eq!(test::function_call("abc()()"), Ok(nested.clone()));
    assert_eq!(test::expression("abc()()"), Ok(nested));

    let with_args = call(
        ident("f"),
        vec![ident("x"), call(ident("g"), vec![ident("y")])],
    );
    assert_eq!(test::function_call("f(x,g(y))"), Ok(with_args.clone()));
    assert_eq!(test::expression("f(x,g(y))"), Ok(with_args));
}
