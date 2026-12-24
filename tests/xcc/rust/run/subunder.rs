// u32 subtraction below zero
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn sub(a: u32, b: u32) -> u32 { a - b }
fn main() {
    let x = sub(1, 2);
    unsafe { putchar(x as i32); }
}
