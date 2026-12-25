// Variables borrowed within a block, where the borrow outlives the block.
fn mk(x: u32) -> u32 {
    x + 1
}

fn borrow_in_if(b: bool) -> u32 {
    let r = if b { &mk(4) } else { &mk(6) };
    let y = mk(100);
    *r + y
}

fn borrow_in_match(n: u32) -> u32 {
    let r = match n {
        0 => &mk(1),
        1 => &mk(5),
        _ => &mk(9),
    };
    let y = mk(100);
    *r + y
}

fn main() {
    assert!(borrow_in_if(true) == 106);
    assert!(borrow_in_if(false) == 108);
    assert!(borrow_in_match(0) == 103);
    assert!(borrow_in_match(1) == 107);
    assert!(borrow_in_match(2) == 111);
}
