typedef enum Command {
	START,
#ifdef ENABLE_A
	A,
#elif defined(ENABLE_B)
	B,
#else
	C,
#endif
	END,
} CommandId;

enum Mode {
#ifdef FAST
	QUICK,
#else
	SLOW,
#endif
	DEFAULT
};

/* A conditional that crosses the opening brace must still pick one branch. */
#ifdef ENABLE_X
enum X {
#else
enum Y {
#endif
	SHARED
};
