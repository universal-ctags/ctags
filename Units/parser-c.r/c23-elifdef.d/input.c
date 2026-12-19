/* C23 #elifdef and #elifndef */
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

#ifdef X
int a2;
#elifdef Y
int b2;
#elifndef Z
int c2;
#else
int d2;
#endif
int e2;
