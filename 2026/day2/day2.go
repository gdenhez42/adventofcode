package main

import (
	"os"
	"fmt"
)

func main() {
	part1()
	part2()
}

func part1() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	pos := 1
	distance := 0
	for _, b := range dat {
		nb := 0
		switch b {
		case 'r':
			nb = 1
		case 'o':
			nb = 2
		case 'y':
			nb = 3
		case 'g':
			nb = 4
		case 'b':
			nb = 5
		case 'v':
			nb = 6
		}
		delta := nb - pos
		if delta <= 0 {
			delta += 6
		}
		distance += delta
		pos = nb
	}

	fmt.Println(distance)
}

func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	var program [6]int 
	for _, chr := range dat {
		switch chr {
		case 'r':
			program[0] += 1
		case 'o':
			program[5] += 1
		case 'y':
			program[4] += 1
		case 'g':
			program[3] += 1
		case 'b':
			program[2] += 1
		case 'v':
			program[1] += 1
		}
	}

	distance := 0
	pos := 0
	for i := 0; i < 6; i++ {
		if program[i] > 0 {
			delta := 6 - i + pos
			distance += 6*(program[i] - 1) + delta
			pos = i
		}
	}

	fmt.Println(distance)
}