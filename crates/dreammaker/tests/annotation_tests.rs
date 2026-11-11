extern crate dreammaker as dm;

use dm::annotation::AnnotationTree;
use dm::{FileId, Lexer, Location, Parser};

#[test]
fn annotation_basic() {
    let code = r#"
/var/foo = bar
/datum/globals
    var/number = 7 + 5
    var/string = foo("Hello [ "world" ]")

    var/baz
    baz = "neat"

    proc/Init()
        world.log << new/obj()
"#
    .trim();

    let context = Default::default();
    let lexer = Lexer::new(&context, FileId::UNKNOWN, code.as_bytes());
    let mut annotations = AnnotationTree::default();
    Parser::new(&context, lexer).parse_annotations_only(&mut annotations);
    context.assert_success();
    println!("len: {}", annotations.len());
    for each in annotations.get_location(Location {
        file: FileId::UNKNOWN,
        line: 9,
        column: 14,
    }) {
        println!("{each:?}");
        for each in annotations.get_range_raw(each.0) {
            println!("    {:?}", each.1);
        }
    }
}

#[test]
fn erroneous_call_keeps_its_arguments_annotation() {
    use dm::annotation::Annotation;
    for code in [
        "/proc/f(a, b)\n/proc/g()\n    f(=)\n",
        "/proc/f(a, b)\n/proc/g()\n    f(1, =)\n",
    ] {
        let context = Default::default();
        let lexer = Lexer::new(&context, FileId::UNKNOWN, code.as_bytes());
        let indents = dm::IndentProcessor::new(&context, lexer);
        let mut annotations = AnnotationTree::default();
        Parser::new(&context, indents).parse_annotations_only(&mut annotations);
        let found = annotations
            .iter()
            .any(|(_, a)| matches!(a, Annotation::ProcArguments(..)));
        assert!(found, "no arguments annotation for {code:?}");
    }
}
