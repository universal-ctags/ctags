namespace n {
    extern int value;
    struct C { static int member; };
    namespace inner { extern int other; }
}
namespace n { namespace second { extern int x; } }
int n::second::x;
int n::value;
int n::C::member;
int n::inner::other;
struct Outer { struct inner { static int member; }; };
int Outer::inner::member;
