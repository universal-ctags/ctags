package constraints

import (
	"io"
	"time"
)

type Float interface {
	~float32 | ~float64
}

type Closer interface {
	Close() error
}

type Mixed interface {
	Closer
	time.Duration |
		*io.PipeWriter
	io.Writer
	CloseWithError(error) error
}

type Record interface {
	~struct {
		Code string
	}
	Name() string
}
