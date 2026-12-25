package main

import (
	"fmt"
	"os"
	"bytes"
	"strconv"
	"math"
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
	lines := bytes.Split(dat, []byte("\r\n"))
	connections := map[int]map[int]struct{}{}
	for _, l := range lines {
		parts := bytes.Split(l, []byte("-"))
		from, err := strconv.Atoi(string(parts[0]))
		if err != nil {
			panic(err)
		}

		for _, d := range bytes.Split(parts[1], []byte(",")) {
			dest, err := strconv.Atoi(string(d))
			if err != nil {
				panic(err)
			}
			_, ok := connections[from]
			if !ok {
				connections[from] = map[int]struct{}{}
			}
			_, ok = connections[dest]
			if !ok {
				connections[dest] = map[int]struct{}{}
			}

			connections[from][dest] = struct{}{}
			connections[dest][from] = struct{}{}			
		}
	}

	corners := []int{}
	for k, c := range connections {
		if len(c) == 2 {
			corners = append(corners, k)
		}
	}

	visited := map[int]struct{}{}
	for len(corners) == 4 {
		newCorners := []int{}
		for _, corner := range corners {
			visited[corner] = struct{}{}
			adjacents := []int{}
			for dest, _ := range connections[corner] {
				_, ok := visited[dest]
				if !ok {
					adjacents = append(adjacents, dest)
					visited[dest] = struct{}{}
				}
			}
			for i := 0; i < len(adjacents); i++ {
				for j := i + 1; j < len(adjacents); j++ {
					for candidate, _ := range connections[adjacents[i]] {
						_, ok := visited[candidate]
						if !ok {
							_, ok = connections[adjacents[j]][candidate]
							if ok {
								newCorners = append(newCorners, candidate)
							}
						}
					}
				}
			}
			
		}
		corners = newCorners
	}

	fmt.Println("Part1", corners[0])
	
}

func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	lines := bytes.Split(dat, []byte("\r\n"))
	connections := map[int]map[int]struct{}{}
	for _, l := range lines {
		parts := bytes.Split(l, []byte("-"))
		from, err := strconv.Atoi(string(parts[0]))
		if err != nil {
			panic(err)
		}

		for _, d := range bytes.Split(parts[1], []byte(",")) {
			dest, err := strconv.Atoi(string(d))
			if err != nil {
				panic(err)
			}
			_, ok := connections[from]
			if !ok {
				connections[from] = map[int]struct{}{}
			}
			_, ok = connections[dest]
			if !ok {
				connections[dest] = map[int]struct{}{}
			}

			connections[from][dest] = struct{}{}
			connections[dest][from] = struct{}{}			
		}
	}

	x := 2026
	l1 := Point{ X: -1, Y: -1 }
	l2 := Point{ X: -1, Y: -1 }
	l3 := Point{ X: -1, Y: -1 }
	lx := Point{ X: -1, Y: -1 }

	corners := []int{}
	for k, c := range connections {
		if len(c) == 2 {
			corners = append(corners, k)
		}
	}

	gridSize := int(math.Sqrt(float64(len(connections))))
	grid := [][]int{}
	
	current := corners[0]
	visited := map[int]struct{}{}

	for i := 0; i < gridSize; i++ {
		grid = append(grid, []int{})
		for j := 0; j < gridSize; j++ {
			visited[current] = struct{}{}
			grid[i] = append(grid[i], current)

			if current == 1 {
				l1 = Point{X: j, Y: i}
			}
			if current == 2 {
				l2 = Point{X: j, Y: i}
			}
			if current == 3 {
				l3 = Point{X: j, Y: i}
			}
			if current == x {
				lx = Point{X: j, Y: i}
			}

			candidates := connections[current]
			if j == gridSize - 1 {
				candidates = connections[grid[i][0]]
			}

			newCurrent := -1
			maxVisited := -1
			for candidate, _ := range candidates {
				_, ok := visited[candidate]

				if !ok {
					nbVisited := 0
					for candidateCon, _ := range connections[candidate] {
						_, ok = visited[candidateCon]
						if ok {
							nbVisited++
						}
					}
					if nbVisited > maxVisited || (nbVisited == maxVisited && len(connections[candidate]) < len(connections[newCurrent])) {
						maxVisited = nbVisited
						newCurrent = candidate
					}
				}
			}
			current = newCurrent
		}
	}

	r1 := Point{X: 47, Y: 30}
	r2 := Point{X: 29, Y: 59}
	r3 := Point{X: 56, Y: 35}

	for j := 0; j < 2; j++ {
		for i := 0; i < 4; i++ {
			d1 := l1.Diff(r1)
			d2 := l2.Diff(r2)
			d3 := l3.Diff(r3)

			if d1 == d2 && d1 == d3 {
				fmt.Println("Part2", lx.Diff(d1))
			}

			l1 = l1.Rot90(gridSize)
			l2 = l2.Rot90(gridSize)
			l3 = l3.Rot90(gridSize)
			lx = lx.Rot90(gridSize)
		}
		l1 = l1.Flip()
		l2 = l2.Flip()
		l3 = l3.Flip()
		lx = lx.Flip()
	}
}

type Point struct {
	X int
	Y int
}

func (p Point) Diff(pt Point) Point {
	return Point{X: p.X-pt.X, Y: p.Y-pt.Y}
}

func (p Point) Flip() Point {
	return Point{X: p.Y, Y: p.X}
}

func (p Point) Rot90(gridSize int) Point {
	return Point{X: gridSize - 1 - p.Y, Y: p.X}
}