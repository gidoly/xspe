// refused: the borrow checker does not pass it
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn main() {
    let mut x = 1;
    let a = &mut x;
    let b = &mut x;
    *a += *b;
}
