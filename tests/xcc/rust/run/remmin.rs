// the least i8 remainder -1
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn rem(a: i8, b: i8) -> i8 { a % b }
fn main() {
    let x = rem(-128, -1);
    unsafe { putchar(x as i32); }
}
