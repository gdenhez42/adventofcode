package main

import (
	"fmt"
	"os"
	"bytes"
	"strconv"
	"errors"
)

var (
	NotEnoughInfo = errors.New("Not enough info")
)

func main() {
	part1()
	part2()
}

type Coord struct {
	X int
	Y int
}

type Unknown interface {
	Location() string
	ComputeCoords(map[string]Coord) (Coord, error)
}

type FromLocation struct {
	location string
	from string
	delta Coord
}

func (u FromLocation) Location() string {
	return u.location
}

func (u FromLocation) ComputeCoords(coords map[string]Coord) (Coord, error) {
	fromCoords, ok := coords[u.from]
	if !ok {
		return Coord{}, NotEnoughInfo
	}
	return Coord{X: fromCoords.X + u.delta.X, Y: fromCoords.Y + u.delta.Y}, nil
}

type BetweenLocations struct {
	location string
	l1 string
	l2 string
}

func (u BetweenLocations) Location() string {
	return u.location
}

func (u BetweenLocations) ComputeCoords(coords map[string]Coord) (Coord, error) {
	l1Coords, ok := coords[u.l1]
	if !ok {
		return Coord{}, NotEnoughInfo
	}
	l2Coords, ok := coords[u.l2]
	if !ok {
		return Coord{}, NotEnoughInfo
	}
	return Coord{X: (l1Coords.X + l2Coords.X)/2, Y: (l1Coords.Y + l2Coords.Y)/2}, nil
}

type OneLocInMiddle struct {
	location string
	l1 string
	middle string
}

func part1() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	lines := bytes.Split(dat, []byte("\r\n"))

	coords := map[string]Coord{}
	unknowns := []Unknown{}
	for _, l := range lines {
		parts := bytes.Split(l, []byte(" "))
		location := string(parts[0])

		if len(parts) == 4 && string(parts[2]) == "at" {
			coord := bytes.Split(parts[3], []byte(","))
			x, err := strconv.Atoi(string(coord[0]))
			if err != nil {
				panic(err)
			}
			y, err := strconv.Atoi(string(coord[1]))
			if err != nil {
				panic(err)
			}
			coords[location] = Coord{X: x, Y: y}
		} else if len(parts) == 5 && string(parts[3]) == "from" {
			from := string(parts[4])
			coord := bytes.Split(parts[2], []byte(","))
			x, err := strconv.Atoi(string(coord[0]))
			if err != nil {
				panic(err)
			}
			y, err := strconv.Atoi(string(coord[1]))
			if err != nil {
				panic(err)
			}
			unknowns = append(unknowns, FromLocation{location: location, from: from, delta: Coord{X: x, Y: y} })
		} else if len(parts) == 6 && string(parts[2]) == "between" {
			unknowns = append(unknowns, BetweenLocations{location: location, l1: string(parts[3]), l2: string(parts[5])})
		}
	}

	shovelFound := func() bool {
		_, found := coords["SHOVEL"]
		return found
	}

	for i := 0; i < len(lines) && !shovelFound(); i++ {
		newUnknowns := []Unknown{}
		for _, unknown := range unknowns {
			coord, err := unknown.ComputeCoords(coords)
			if err == nil {
				coords[unknown.Location()] = coord
			} else {
				newUnknowns = append(newUnknowns, unknown)
			}
		}
		unknowns = newUnknowns
	}

	fmt.Println("Part1", coords["SHOVEL"])
}

type Links struct {
	Lines map[int]struct{}
	Deps map[string]struct{}
}


func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	lines := bytes.Split(dat, []byte("\r\n"))

	links := map[string]Links{}
	for i, l := range lines {
		parts := bytes.Split(l, []byte(" "))
		location := string(parts[0])

		link, ok := links[location]
		if !ok {
			link = Links{
				Lines: map[int]struct{}{},
				Deps: map[string]struct{}{},
			}
		}
		link.Lines[i] = struct{}{}

		if len(parts) == 5 && string(parts[3]) == "from" {
			from := string(parts[4])
			linkFrom, ok := links[from]
			if !ok {
				linkFrom = Links{
					Lines: map[int]struct{}{},
					Deps: map[string]struct{}{},
				}
			}
			linkFrom.Lines[i] = struct{}{}
			linkFrom.Deps[location] = struct{}{}
			link.Deps[from] = struct{}{}
			links[from] = linkFrom
			
		} else if len(parts) == 6 && string(parts[2]) == "between" {
			l1 := string(parts[3])
			link1, ok := links[l1]
			if !ok {
				link1 = Links{
					Lines: map[int]struct{}{},
					Deps: map[string]struct{}{},
				}
			}
			l2 := string(parts[5])
			link2, ok := links[l2]
			if !ok {
				link2 = Links{
					Lines: map[int]struct{}{},
					Deps: map[string]struct{}{},
				}
			}
			link1.Lines[i] = struct{}{}
			link1.Deps[location] = struct{}{}
			link1.Deps[l2] = struct{}{}
			links[l1] = link1
			link2.Lines[i] = struct{}{}
			link2.Deps[location] = struct{}{}
			link2.Deps[l1] = struct{}{}
			links[l2] = link2
			link.Deps[l1] = struct{}{}
			link.Deps[l2] = struct{}{}
		}
		links[location] = link
	}

	visited := map[string]struct{}{}
	equationLines := map[int]struct{}{}
	toVisit := map[string]struct{}{
		"X": struct{}{},
	}

	for len(toVisit) > 0 {
		for location, _ := range toVisit {
			visited[location] = struct{}{}
			link := links[location]
			for line, _ := range link.Lines {
				equationLines[line] = struct{}{}
			}
		}

		toVisitNext := map[string]struct{}{}
		for location, _ := range toVisit {
			link := links[location]
			for dep, _ := range link.Deps {
				_, ok := visited[dep]
				if !ok {
					toVisitNext[dep] = struct{}{}
				}
			}
		}
		toVisit = toVisitNext
	}

	locationsX := map[string]int{}
	locationsY := map[string]int{}
	i := 0
	for v, _ := range visited {
		locationsX[v] = i
		locationsY[v] = i
		i++
	}

	equationsX := make([][]int, len(equationLines))
	equationsY := make([][]int, len(equationLines))
	i = 0
	for l, _ := range equationLines {
		equationsX[i] = make([]int, len(visited) + 1)
		equationsY[i] = make([]int, len(visited) + 1)

		parts := bytes.Split(lines[l], []byte(" "))
		location := string(parts[0])

		if len(parts) == 4 && string(parts[2]) == "at" {
			coord := bytes.Split(parts[3], []byte(","))
			x, err := strconv.Atoi(string(coord[0]))
			if err != nil {
				panic(err)
			}
			y, err := strconv.Atoi(string(coord[1]))
			if err != nil {
				panic(err)
			}
			equationsX[i][locationsX[location]] = 1
			equationsX[i][len(visited)] = x
			equationsY[i][locationsY[location]] = 1
			equationsY[i][len(visited)] = y

		} else if len(parts) == 5 && string(parts[3]) == "from" {
			from := string(parts[4])
			coord := bytes.Split(parts[2], []byte(","))
			x, err := strconv.Atoi(string(coord[0]))
			if err != nil {
				panic(err)
			}
			y, err := strconv.Atoi(string(coord[1]))
			if err != nil {
				panic(err)
			}

			equationsX[i][locationsX[location]] = 1
			equationsX[i][locationsX[from]] = -1
			equationsX[i][len(visited)] = x
			equationsY[i][locationsY[location]] = 1
			equationsY[i][locationsY[from]] = -1
			equationsY[i][len(visited)] = y
		} else if len(parts) == 6 && string(parts[2]) == "between" {
			l1 := string(parts[3])
			l2 := string(parts[5])
			equationsX[i][locationsX[location]] = -2
			equationsX[i][locationsX[l1]] = 1
			equationsX[i][locationsX[l2]] = 1
			equationsY[i][locationsY[location]] = -2
			equationsY[i][locationsY[l1]] = 1
			equationsY[i][locationsY[l2]] = 1
		}
		i++
	}

	x := solve(equationsX, locationsX)
	y := solve(equationsY, locationsY)
	fmt.Println("Part2", x,y)
}

func solve(equations [][]int, allLocations map[string]int) int {
	swapColumns := func(i int, j int) {
		for k, index := range allLocations {
			if index == i {
				allLocations[k] = j
			} else if index == j {
				allLocations[k] = i
			}
		}
		for k := 0; k < len(equations); k++ {
			temp := equations[k][i]
			equations[k][i] = equations[k][j]
			equations[k][j] = temp
		}
	}

	swapLines := func(i int, j int) {
		for k := 0; k < len(equations[i]); k++ {
			temp := equations[i][k]
			equations[i][k] = equations[j][k]
			equations[j][k] = temp
		}
	}

	var gcd func(int, int) int
	gcd = func(i int, j int) int {
		if i < 0 {
			i = 0 - i
		}
		if j < 0 {
			j = 0 - j
		}

		if i == 0 {
			return j
		}
		return gcd(j % i, i)
	}

	// step 1: upper diagonal matrix
	maxIdx := len(equations) - 1
	for k := 0; k < len(equations); k++ {
		// find line with non 0 index at column k
		found := equations[k][k] != 0
		if !found {
			for i := k+1; i < len(equations) && !found; i++ {
				if equations[i][k] != 0 {
					swapLines(i,k)
					found = true
				}
			}
		}

		if !found {
			for i := k+1; i < len(equations[k]) && !found; i++ {
				if equations[k][i] != 0 {
					swapColumns(i,k)
					found = true
				}
			}
		}

		if found {
			for i := k+1; i < len(equations); i++ {
				nb1 := equations[k][k]
				nb2 := equations[i][k]
				for j := k; j < len(equations[k]); j++ {
					equations[i][j] = nb1*equations[i][j] - nb2*equations[k][j]
				}
				d := equations[i][k]
				for j := k; j < len(equations[k]); j++ {
					d = gcd(d, equations[i][j])
				}
				for j := k; j < len(equations[k]); j++ {
					equations[i][j] = equations[i][j] / d
				}
			}
		} else {
			maxIdx = k
			break
		}
	}
	

	// step2 : diagonal matrix
	for k := maxIdx; k >= 0; k-- {
		for i := 0; i < k; i++ {
			nb1 := equations[k][k]
			nb2 := equations[i][k]
			for j := 0; j < len(equations[k]); j++ {
				equations[i][j] = nb1*equations[i][j] - nb2*equations[k][j]
			}
			d := equations[i][k]
			for j := i; j < len(equations[k]); j++ {
				d = gcd(d, equations[i][j])
			}
			for j := i; j < len(equations[k]); j++ {
				equations[i][j] = equations[i][j] / d
			}
		}
	}

	return equations[allLocations["X"]][len(allLocations)] / equations[allLocations["X"]][allLocations["X"]]
}