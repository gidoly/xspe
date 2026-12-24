// every construct that rust/toir.lisp lowers
unsafe extern "C" {
    fn putchar(c: i32) -> i32;
}
fn put(c: u8) {
    unsafe { putchar(c as i32); }
}
fn unum(n: u64) {
    if n >= 10 { unum(n / 10); }
    put((n % 10) as u8 + b'0');
}
fn line(n: i64) {
    if n < 0 { put(b'-'); unum((!(n as u64)) + 1); } else { unum(n as u64); }
    put(b'\n');
}

struct P { x: i32, y: i64, tag: u8 }
struct Q(u16, P, bool);
enum Shape { Dot, Square(u32), Rect { w: u32, h: u32 }, Pair(P, i8) }
enum Colour { Red = 3, Green, Blue = -2 }
const LIMIT: i32 = 7;
const NEG: i64 = -9;

impl P {
    fn new(x: i32, y: i64) -> P { P { x, y, tag: 1 } }
    fn sum(&self) -> i64 { self.x as i64 + self.y + self.tag as i64 }
    fn bump(&mut self, d: i32) { self.x += d; }
    fn into_y(self) -> i64 { self.y }
}

fn area(s: &Shape) -> u32 {
    match s {
        Shape::Dot => 0,
        Shape::Square(a) => *a * *a,
        Shape::Rect { w, h: height } => *w * *height,
        Shape::Pair(p, k) if p.x > 0 => p.x as u32 + *k as u32,
        Shape::Pair(..) => 99,
    }
}

fn class(n: i32) -> u8 {
    match n {
        -5..=-1 => b'n',
        0 => b'z',
        1 | 2 | 3 => b's',
        LIMIT => b'l',
        8..100 => b'm',
        100.. => b'h',
        _ => b'o',
    }
}

fn swap(a: &mut i32, b: &mut i32) { let t = *a; *a = *b; *b = t; }
fn twice(x: i32) -> i32 { x * 2 }
fn thrice(x: i32) -> i32 { x * 3 }
fn apply(f: fn(i32) -> i32, v: i32) -> i32 { f(v) }
fn side(n: &mut i32, v: bool) -> bool { *n = *n * 10 + 1; v }
fn triple(n: u64) -> (u64, u64, u64) { (n, n + 1, n + 2) }
fn make(n: i32) -> Q { Q(n as u16, P::new(n, n as i64 * 1000), n % 2 == 0) }

fn sieve() -> u32 {
    let mut composite = [false; 200];
    let mut count = 0;
    let mut i = 2;
    while i < 200 {
        if !composite[i] {
            count += 1;
            let mut j = i * i;
            while j < 200 {
                composite[j] = true;
                j += i;
            }
        }
        i += 1;
    }
    count
}

fn sort(a: &mut [i16; 8]) {
    let mut i = 1;
    while i < 8 {
        let mut j = i;
        while j > 0 && a[j - 1] > a[j] {
            let t = a[j];
            a[j] = a[j - 1];
            a[j - 1] = t;
            j -= 1;
        }
        i += 1;
    }
}

fn main() {
    let mut p = P::new(3, -500);
    p.bump(4);
    line(p.sum());
    line(p.into_y());
    let shapes = [Shape::Dot, Shape::Square(12), Shape::Rect { w: 3, h: 5 }, Shape::Pair(P::new(2, 0), 6),
        Shape::Pair(P::new(-2, 0), 6)];
    let mut i = 0;
    while i < 5 {
        line(area(&shapes[i]) as i64);
        i += 1;
    }
    let mut k = -7;
    loop {
        put(class(k));
        k += 1;
        if k > 10 { break; }
    }
    put(class(100));
    put(b'\n');
    let mut x = 1;
    let mut y = 2;
    swap(&mut x, &mut y);
    line((x * 10 + y) as i64);
    line(apply(twice, 21) as i64);
    let f: fn(i32) -> i32 = if x > 1 { thrice } else { twice };
    line(f(5) as i64);
    let (a, b, c) = triple(40);
    line((a * b + c) as i64);
    let q = make(9);
    line(q.0 as i64 + q.1.sum() + if q.2 { 1 } else { 2 });
    let Q(z, P { y: yy, .. }, _) = make(10);
    line(z as i64 + yy);
    line(sieve() as i64);
    let mut v: [i16; 8] = [5, -3, 99, 0, -30000, 12, 7, 7];
    sort(&mut v);
    let mut i = 0;
    while i < 8 { line(v[i] as i64); i += 1; }
    line(Colour::Red as i64);
    line(Colour::Green as i64);
    line(Colour::Blue as i64);
    let c = Colour::Green;
    line(c as u8 as i64);
    line(NEG);
    line((-1i32 as u32) as i64);
    line((200u8 as i8) as i64);
    line(('A' as u32) as i64);
    put(b'd' as char as u8);
    let t = true & !false ^ false;
    put(if t && (x < 0 || y > 0) { b'T' } else { b'F' });
    put(b'\n');
    let mut grid = [[0u8; 3]; 3];
    grid[1][2] = 7;
    grid[2][0] = grid[1][2];
    line(grid[2][0] as i64);
    let mut tup = (1, (2, 3));
    tup = (tup.1.0, (tup.0, tup.1.1));
    line((tup.0 * 100 + tup.1.0 * 10 + tup.1.1) as i64);
    let r = &mut tup;
    r.0 = 50;
    line(tup.0 as i64);
    line((-17 / 5) * 10 + (-17 % 5));
    line(((1u64 << 40) >> 3) as i64);
    line((-64i32 >> 3) as i64);
    let mut n = 0;
    let both = side(&mut n, false) && side(&mut n, true);
    let either = side(&mut n, true) || side(&mut n, false);
    line(n as i64);
    line(both as i64 * 10 + either as i64);
}
