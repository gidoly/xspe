// C++ mangling ABI test: Itanium, MSVC (x64/x86) and Embarcadero (Borland)

extern "C" {
int c_api(int x);
}

int g_int = 1;
const int g_cint = 2;
int *g_ptr = 0;
const int *g_cptr = 0;

void f_void();
bool f_prims1(char a, signed char b, unsigned char c, wchar_t d, short e, unsigned short f);
unsigned long long f_prims2(int a, unsigned int b, long c, unsigned long d, long long e, float f, double g);
void f_chars(char8_t a, char16_t b, char32_t c);

int over(int x);
int over(double x);
int over(const char *s);

void f_refs(int *p, const int *cp, int &r, const int &cr, int &&rr);
void f_fnptr(int (*cb)(int, double));
void f_var(int n, ...);

struct Vec {
    int x;
    int y;
    static int count;
    Vec(int a, int b) : x(a), y(b) {}
    int dot(const Vec &o) const { return x * o.x + y * o.y; }
    static int zero() { return 0; }
    int operator[](int i) const { return i == 0 ? x : y; }
    int operator()(int a, int b) const { return x * a + y * b; }
    Vec operator+(const Vec &o) const { return Vec(x + o.x, y + o.y); }
    bool operator==(const Vec &o) const { return x == o.x && y == o.y; }
};

class Widget {
    int id;
    void priv_fn(int a) { id = a; }
protected:
    int prot_fn(int a) const { return id + a; }
public:
    static int s_pub;
    Widget(int a) : id(a) {}
    int pub_fn(int a) const { return id + a; }
};

enum Color { Red = 0, Blue = 1 };
enum class Mode { Fast = 1, Slow = 2 };

Vec make_vec(int a, int b);
int use_enum(Color c, Mode m);

void rep_ptr(const char *a, const char *b, int n, const char *c);
void rep_udt(Vec *a, Widget &b, Vec *c, Widget &d);

namespace alpha {
namespace beta {
int g_ns = 3;
int compute(int a, int b) { return a + b; }
struct Tag {
    int v;
    int get() const { return v; }
};
int take_tag(const Tag &a, const Tag &b);
}
}

template<typename T>
T t_add(T a, T b) {
    return a + b;
}

int main() {
    int a = t_add<int>(1, 2);
    double b = t_add<double>(1.0, 2.0);
    return a + (b > 0.0 ? 0 : 1);
}
