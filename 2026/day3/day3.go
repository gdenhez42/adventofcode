package main

import (
	"fmt"
	"os"
	"bytes"
)

func main() {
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

	fmt.Println(nbsquares)
}