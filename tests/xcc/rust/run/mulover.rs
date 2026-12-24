// i64 multiplication: -1 by the least value
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn mul(a: i64, b: i64) -> i64 { a * b }
fn main() {
    let x = mul(-1, -9223372036854775808);
    unsafe { putchar(x as i32); }
}
