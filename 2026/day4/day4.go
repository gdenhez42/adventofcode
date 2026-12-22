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
	barcodes := bytes.Split(dat, []byte("\r\n"))

	totalCost := 0
	for _, barcode := range barcodes {
		minCost := -1
		barcodelen := len(barcode)
		l := 1
		for l <= barcodelen && minCost == -1 {
			pattern := make([]byte, l)
			for i := 0; i < l; i++ {
				pattern[i] = '?'
			}

			found := true
			for i := 0; i < barcodelen && found; i++ {
				if barcode[i] != '?' {
					if pattern[i%l] == '?' {
						pattern[i%l] = barcode[i]
					}
					if barcode[i] != pattern[i%l] {
						found = false
					}
				}
			}
			if found {
				minCost = l
			}

			l++
		}
		totalCost += minCost
	}

	fmt.Println("Part1", totalCost)
}

func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	barcode := bytes.ReplaceAll(dat, []byte("\r\n"), []byte(""))

	totalCost := -1
	barcodelen := len(barcode)
	l := 1
	for l <= barcodelen && totalCost == -1 {
		pattern := make([]byte, l)
		for i := 0; i < l; i++ {
			pattern[i] = '?'
		}

		found := true
		for i := 0; i < barcodelen && found; i++ {
			if barcode[i] != '?' {
				if pattern[i%l] == '?' {
					pattern[i%l] = barcode[i]
				}
				if barcode[i] != pattern[i%l] {
					found = false
				}
			}
		}
		if found {
			totalCost = l
		}

		l++
	}

	fmt.Println("Part2", totalCost)
}