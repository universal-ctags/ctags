// C++23 #elifdef and #elifndef
#if 0
int a0;
#elifdef X
int b0;
#endif

#if 0
int a1;
#elifndef X
int b1;
#else
int c1;
#endif
int d1;

namespace N {
#if 0
void f0 (void);
#elifdef Y
void f1 (void);
#elifndef Z
void f2 (void);
#endif
}
