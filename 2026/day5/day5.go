package main

import (
	"fmt"
	"os"
	"bytes"
)

func main() {
	part1()
	part2()
}

func part1() {
	
	buttons := readButtons("input.txt")
	numbers := map[int]struct{}{}
	
	for i := 0; i < len(buttons); i++ {
		nb1 := 0
		nb1 = buttons[i].Press(nb1)
		numbers[nb1] = struct{}{}

		for j := 0; j < len(buttons); j++ {
			nb2 := 0
			nb2 = buttons[i].Press(nb2)
			nb2 = buttons[j].Press(nb2)
			numbers[nb2] = struct{}{}

			for k := 0; k < len(buttons); k++ {
				nb3 := 0
				nb3 = buttons[i].Press(nb3)
				nb3 = buttons[j].Press(nb3)
				nb3 = buttons[k].Press(nb3)
				numbers[nb3] = struct{}{}
			}
		}
	}

	sum := 0
	for k, _ := range numbers {
		sum += k
	}
	fmt.Println("Part1", sum)
}

func part2() {
	buttons := readButtons("input.txt")
	visited := map[int]struct{}{
		0: struct{}{},
	}
	lastVisited := map[int]struct{}{
		0: struct{}{},
	}
	for len(lastVisited) > 0 {
		nextVisited := map[int]struct{}{}
		for nb, _ := range lastVisited {
			for i := 0; i < len(buttons); i++ {
				nextNb := buttons[i].Press(nb)
				if nextNb < 10000 {
				_, ok := visited[nextNb]
					if !ok {
						visited[nextNb] = struct{}{}
						nextVisited[nextNb] = struct{}{}
					}
				}
			}
		}
		lastVisited = nextVisited
	}

	sum := 0
	for k, _ := range visited {
		sum += k
	}
	fmt.Println("Part2", sum)
}


func readButtons(filename string) []Button {
	dat, err := os.ReadFile(filename)
	if err != nil {
		panic(err)
	}

	readNb := func(data []byte) int {
		nb := 0
		for i := 0; i < len(data); i++ {
			nb = nb*10 + int(data[i] - '0')
		}
		return nb
	}

	buttons := []Button{}
	for _, buttondat := range(bytes.Split(dat, []byte(" "))) {
		buttondat := buttondat[1:len(buttondat)-1]
		
		switch buttondat[0] {
		case '*':
			nb := readNb(buttondat[1:])
			buttons = append(buttons, MultBtn{nb: nb})
		case '/':
			nb := readNb(buttondat[1:])
			buttons = append(buttons, DivBtn{nb: nb})
		case 'o':
			buttons = append(buttons, OctBtn{})
		case 'b':
			buttons = append(buttons, BkspBtn{})
		default:
			parts := bytes.Split(buttondat, []byte("->"))
			if (len(parts) == 1) {
				nb := readNb(parts[0])
				buttons = append(buttons, AppendBtn{nb: nb})
			}
			if (len(parts) == 2) {
				from := readNb(parts[0])
				to := readNb(parts[1])
				buttons = append(buttons, ReplaceBtn{from: from, to: to})
			}
		}

	}
	return buttons
}



type Button interface {
	Press(int) int
}

type AppendBtn struct {
	nb int
}

func(b AppendBtn) Press(nb int) int {
	return nb*10 + b.nb
}

type MultBtn struct {
	nb int
}

func (b MultBtn) Press(nb int) int {
	return nb * b.nb
}

type DivBtn struct {
	nb int
}

func (b DivBtn) Press(nb int) int {
	return nb/b.nb
}

type ReplaceBtn struct {
	from int
	to int
}

func (b ReplaceBtn) Press(nb int) int {
	if b.from == 0 && nb == 0 {
		return b.to
	}

	digits := []int{}
	for nb > 0 {
		d := nb%10
		if d == b.from {
			d = b.to
		}
		digits = append(digits, d)
		nb = nb/10
	}
	r := 0
	for i := 1; i <= len(digits); i++ {
		r = 10*r + digits[len(digits)-i]
	}
	return r
}

type OctBtn struct {}

func (_ OctBtn) Press(nb int) int {
	digits := []int{}
	for nb > 0 {
		digits = append(digits, nb%8)
		nb = nb/8
	}
	r := 0
	for i := 1; i <= len(digits); i++ {
		r = 10*r + digits[len(digits)-i]
	}

	return r
}

type BkspBtn struct {}

func (_ BkspBtn) Press(nb int) int {
	return nb / 10
}