// a divisor that is zero
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn div(a: u8, b: u8) -> u8 { a / b }
fn main() {
    let x = div(1, 0);
    unsafe { putchar(x as i32); }
}
