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
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	grid := bytes.Split(dat, []byte("\r\n"))
	gridlen := len(grid)

	nbsquares := 0
	for i := 0; i < gridlen; i++ {
		for j := 0; j < gridlen; j++ {
			if grid[i][j] == '#' {
				maxk := min(gridlen-i, gridlen-j)
				for k := 1; k < maxk; k++ {
					if grid[i][j+k] == '#' && grid[i+k][j] == '#' && grid[i+k][j+k] == '#' {
						nbsquares++
					}
				}
			}
		}
	}

	fmt.Println("Part1", nbsquares)
}

func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	grid := bytes.Split(dat, []byte("\r\n"))
	gridlen := len(grid)

	nbsquares := 0
	for y := 0; y < gridlen; y++ {
		for x := 0; x < gridlen; x++ {
			maxSize := min(gridlen-x, gridlen-y)
			for s := 1; s < maxSize; s++ {
				for r := 0; r < s; r++ {
					if grid[y][x+r] == '#' && grid[y+r][x+s] == '#' && grid[y+s][x+s-r] == '#' && grid[y+s-r][x] == '#' {
						nbsquares++
					}
				}
			}
		}
	}

	fmt.Println("Part2", nbsquares)
}