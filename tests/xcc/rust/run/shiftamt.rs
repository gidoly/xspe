// a shift by the width
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn shl(a: u16, b: u32) -> u16 { a << b }
fn main() {
    let x = shl(1, 16);
    unsafe { putchar(x as i32); }
}
