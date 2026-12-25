package values

import (
	"reflect"
	"sync"
)

var (
	hook = func() {
		first := 1
		println(first)
	}
	afterFuncLiteral = 1

	once            = sync.OnceValue(func() int { return 1 })()
	afterCallOfCall = 2

	table              = map[string]func(int) int{"x": double}["x"](1)
	afterCallOfElement = 3

	stringType       = reflect.TypeFor[string]()
	afterGenericCall = 4
)

func double(n int) int {
	return n * 2
}

const (
	size            = len([3]int{1, 2, 3})
	afterConversion = 5

	mask = size |
		afterConversion
)
