use dreamchecker::test_helpers::*;

#[test]
fn field_access() {
    let code = r##"
/proc/test()
    var/list/L = list()
    L[1].name
    L?[1].name
    var/atom/movable/particle_holder = new
    particle_holder.particles.height
"##
    .trim();
    #[rustfmt::skip]
    check_errors_match(code, &[
        (3, 9, "field access requires static type: \"name\""),
        (4, 10, "field access requires static type: \"name\""),
    ]);
}

#[test]
fn proc_call() {
    let code = r##"
/proc/test()
    var/list/L = list()
    L[1].foo()
    L?[1].foo()
/mob/proc/foo()
"##
    .trim();
    #[rustfmt::skip]
    check_errors_match(code, &[
        (3, 9, "proc call requires static type: \"foo\""),
        (4, 10, "proc call requires static type: \"foo\""),
    ]);
}

#[test]
fn return_type() {
    let code = r##"
/mob/proc/test()
    viewers()[1].foo()
    orange()[1].foo()
/mob/proc/foo()
"##
    .trim();
    #[rustfmt::skip]
    check_errors_match(code, &[
        (3, 16, "undefined proc: \"foo\" on /atom"),
    ]);
}

#[test]
fn builtin_var_types() {
    let code = r##"
/proc/test(atom/A, atom/movable/M, callee/C, image/I, alist/AL)
    newlist().len
    pixloc(1, 1, 1).Copy().step_x
    vector(1, 2).Copy().x
    world.params.len
    C.args.len
    C.usr.ckey
    A.appearance.override
    I.contents.len
    M.bounds
    AL.vars
    C.proc.category
    C.invisibility
    pixloc(1, 1, 1).Copy().size
    A.bounds
    C.proc.tag
"##
    .trim();
    #[rustfmt::skip]
    check_errors_match(code, &[
        (14, 27, "undefined field: \"size\" on /pixloc"),
        (15, 6, "undefined field: \"bounds\" on /atom"),
        (16, 11, "undefined field: \"tag\" on procpath"),
    ]);
}

#[test]
fn builtin_return_types() {
    let code = r##"
/datum/thing
    var/foo
/mob/proc/test()
    var/list/L = list()
    var/alist/A = alist()
    matrix().Turn(90).a
    transform.Scale(2).Translate(1, 1).f
    vector(1, 2).Normalize().x
    image("x").icon_state
    L.Copy().len
    A.Copy()["k"]
    params2list("a").len
    get_steps_to(src, src).len
    get_step_to(src, src).density
    pixloc(1, 1, 1).step_x
    sound("x").volume
    filter(type="drop_shadow", x=1, name="s").name
    new /datum/thing().foo
    (new /list(3))[1]
    new /datum/thing().nonexistent
    matrix().Turn(90).nonexistent
"##
    .trim();
    #[rustfmt::skip]
    check_errors_match(code, &[
        (20, 23, "undefined field: \"nonexistent\" on /datum/thing"),
        (21, 22, "undefined field: \"nonexistent\" on /matrix"),
    ]);
}
