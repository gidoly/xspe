// the least i16 negated
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn neg(a: i16) -> i16 { -a }
fn main() {
    let x = neg(-32768);
    unsafe { putchar(x as i32); }
}
