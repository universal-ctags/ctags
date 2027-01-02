package x

type Pair[K comparable, V any] struct {
	Key K
	Val V
}

func (p *Pair[K, V]) Swap() (V, K) {
	return p.Val, p.Key
}

func (p Pair[K, V]) First() K {
	return p.Key
}

func (b *Box[T]) Get() T {
	return b.v
}

type Box[T any] struct {
	v T
}
