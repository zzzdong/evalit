use evalit::{Environment, eval};

fn main() {
    let mut env = Environment::new();

    let script = r#"
    let sum = 0;
    for i in 0..=10 {
        sum += i;
    }

    return sum;
    "#;

    let retval = eval::<i64>(script, env).unwrap();

    println!("ret: {retval:?}");

    assert_eq!(retval, Some(55));
}
