// refused: a generic function
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn id<T>(x: T) -> T { x }
fn main() {
    unsafe { putchar(id(97)); }
}
