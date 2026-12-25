package main

import (
	"fmt"
	"os"
	"bytes"
	"strconv"
)

func main() {
	part1()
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