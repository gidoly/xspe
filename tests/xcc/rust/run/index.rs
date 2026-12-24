// an index past the end of an array
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn get(a: &[u8; 4], i: usize) -> u8 { a[i] }
fn main() {
    let a = [1, 2, 3, 4];
    let x = get(&a, 4);
    unsafe { putchar(x as i32); }
}
