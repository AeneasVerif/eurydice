fn bar() {
    let mut i = 0;
    for j in (0..24).step_by(6) {
        i = i + j;
    }
    assert_eq!(i, 36);
}

fn main1() {
    bar();
    let mut i = 0;
    for j in (0..24).step_by(6) {
        i = i + j;
    }
    for j in (0..24).step_by(6) {
        i = i + j;
    }
}

fn main2() {
    main1();
    for j in (0..24).step_by(6) {
    }
    for j in (0..24).step_by(6) {
    }
}

// The step is a variable, not a constant.
fn variable_step(n: usize) -> usize {
    let mut count = 0;
    for _ in (1..20usize).step_by(n) {
        count += 1;
    }
    count
}

fn main() {
    main2();
    assert_eq!(variable_step(5), 4);
    for j in 0..24 {
    }
    for j in 0..24 {
    }
}
