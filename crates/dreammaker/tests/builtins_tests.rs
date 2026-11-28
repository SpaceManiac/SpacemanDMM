extern crate dreammaker as dm;

use dm::ast::{Expression, Statement, Term};
use dm::{Context, Parser, Preprocessor};
use dm::{objtree::ObjectTree, preprocessor::DefineMap};

fn with_code<F: FnOnce(Context, ObjectTree)>(code: &'static str, f: F) {
    let context = Context::default();
    let path = std::path::PathBuf::from(r"test.dm");
    let pp = Preprocessor::from_buffer(&context, path, code.trim());
    let mut parser = Parser::new(&context, pp);
    parser.enable_procs();
    let tree = parser.parse_object_tree();
    f(context, tree)
}

#[test]
fn check_builtin_types() {
    let ot = ObjectTree::with_builtins();
    assert!(ot.iter_types().count() >= 28);
    for each in ot.iter_types() {
        eprintln!("{:?}", each);
    }
}

#[test]
fn check_builtin_macros() {
    let ot = DefineMap::with_builtins();
    assert!(ot.len() >= 100);
}

#[test]
fn exception_macro_passes_file_and_line() {
    with_code(
        r#"
/proc/test()
    throw EXCEPTION("oops")
"#,
        |context, tree| {
            context.assert_success();
            let proc = tree.root().get_proc("test").unwrap();
            let code = proc.get().code.as_ref().unwrap();
            let Statement::Throw(Expression::Base { term, .. }) = &code[0].elem else {
                panic!("expected throw, got {:?}", code[0].elem);
            };
            let Term::NewPrefab {
                prefab,
                args: Some(args),
            } = &term.elem
            else {
                panic!("expected new /exception(...), got {:?}", term.elem);
            };
            assert_eq!(prefab.path.to_string(), "/exception");
            let args: Vec<_> = args
                .iter()
                .map(|arg| match arg {
                    Expression::Base { term, .. } => term.elem.clone(),
                    other => panic!("unexpected argument {other:?}"),
                })
                .collect();
            assert_eq!(
                args,
                [
                    Term::String("oops".into()),
                    Term::String("test.dm".into()),
                    Term::Int(2),
                ]
            );
        },
    );
}
