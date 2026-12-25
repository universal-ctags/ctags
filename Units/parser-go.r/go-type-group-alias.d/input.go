package main

type (
	Name = string
	User struct {
		ID   int
		Name Name
	}
	Store interface {
		Find(id int) User
	}
	Count int
	Total = int
	Limit int
)
