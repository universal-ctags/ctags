package x

// Taken from https://go.dev/ref/spec#Function_types
func min[T ~int|~float64](x, y T) T {
	if x < y {
		return x
	}
	return y
}


// Taken from podman/vendor/golang.org/x/exp/slices/slices.go
func EqualFunc[S1 ~[]E1, S2 ~[]E2, E1, E2 any](s1 S1, s2 S2, eq func(E1, E2) bool) bool {
	if len(s1) != len(s2) {
		return false
	}
	for i, v1 := range s1 {
		v2 := s2[i]
		if !eq(v1, v2) {
			return false
		}
	}
	return true
}

func F0[L ~[]M, M comparable, _, G any](s L, v M) int {
    return -1
}

func F1[N ~[]O, O comparable, _ any](s N, v O) int {
    return -1
}

func F2[T interface{ Foo(x int) error }](x T) {}
func F3[T chan int](x T) {}
func F4[T interface{ ~struct{ X int } }](x T) {}

// podman/vendor/github.com/containers/image/v5/internal/set/set.go
type Set[E comparable] struct {
	m map[E]struct{}
}

func New[E comparable]() *Set[E] {
	return &Set[E]{
		m: map[E]struct{}{},
	}
}

// Taken from https://go.dev/ref/spec#Type_definitions
type List[T any] struct {
	next  *List[T]
	value T
}

// Aliases
type List2[X any] = []X
type Assoc[K comparable, V any] = map[K]V

// Taken from podman/vendor/github.com/digitalocean/go-libvirt/remote_protocol.gen.go
const (
	UUIDBuflen = 256
	k          = 3
)
type UUID [UUIDBuflen]byte
type A [UUIDBuflen+1]byte
type B [1<<k]byte
type C [UUIDBuflen*2]int
type D[T <-chan int] struct{}
