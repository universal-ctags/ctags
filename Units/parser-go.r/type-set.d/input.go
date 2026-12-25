package constraints

import (
	"io"
	"iter"
	"time"
)

type Float interface{ ~float32 | ~float64 }

type Closer interface{ Close() error }

type Mixed interface {
	Closer
	time.Duration | // the union continues on the next line
		*io.PipeWriter
	io.Writer
	CloseWithError(error) error
}

type Record interface {
	~struct {
		Code string
	}
	Times() iter.Seq[time.Duration]
	Name() string
}

type Composite interface {
	iter.Seq2[string, error] | []byte | map[string]int | chan<- int | func(int) string
	interface{ Close() error }
	comparable
}
