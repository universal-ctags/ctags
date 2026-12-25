package constraints

type Record interface {
	~struct {
		Code string
	}
	Name() string
}
