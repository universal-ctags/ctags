static void foo(int a, int b, int c) {}

void invoke(const char *name,
            int /* result */ (*callback)(int, int)) {}

@interface Example
- (void)run:(int /* count */)value;
@end

int count(void);

void filter(char end = ')', int n = 1);
void sample(char buf[sizeof(')')]);
void escape(char quote = '\'', char slash = '\\', int n = 1'000);
