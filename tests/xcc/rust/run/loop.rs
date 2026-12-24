// a while loop, recursion and signed output
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}

fn put(c: u8) {
    unsafe {
        putchar(c as i32);
    }
}

fn print_num(n: i64) {
    if n < 0 {
        put(b'-');
        print_num(-n);
        return;
    }
    if n >= 10 {
        print_num(n / 10);
    }
    put((n % 10) as u8 + b'0');
}

fn main() {
    let mut i = 0;
    while i < 5 {
        print_num(i * i - 7);
        put(b'\n');
        i += 1;
    }
}
