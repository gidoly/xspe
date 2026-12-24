// refused: a for loop
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn main() {
    for c in [97, 10] {
        unsafe { putchar(c); }
    }
}
