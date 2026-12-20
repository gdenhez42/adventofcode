package main

import (
	"fmt"
	"os"
	"strings"
	"strconv"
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
	lines := strings.Split(string(dat), "\r\n")
	occurences := make(map[int]int)
	for _, l := range lines {
		num, err := strconv.Atoi(l)
		if err != nil {
			panic(err)
		}
		occ, ok := occurences[num]
		if ok {
			occurences[num] = occ + 1
		} else {
			occurences[num] = 1
		}
	}

	var topOcc [4]struct{
		occurence int
		value int
	}

	for val, occ := range occurences {
		topOcc[0] = struct{
			occurence int
			value int
		}{occ, val}

		for i := 1; i < 4; i++ {
			if topOcc[i-1].occurence > topOcc[i].occurence {
				temp := topOcc[i]
				topOcc[i] = topOcc[i-1]
				topOcc[i-1] = temp
			}
		}
	}
	
	fmt.Println("Part1:", topOcc[3].value * topOcc[2].value * topOcc[1].value)
}

func part2() {
    dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	lines := strings.Split(string(dat), "\r\n")
	occurences := make(map[int]int)
	for _, l := range lines {
		num, err := strconv.Atoi(l)
		if err != nil {
			panic(err)
		}
		occ, ok := occurences[num]
		if ok {
			occurences[num] = occ + 1
		} else {
			occurences[num] = 1
		}
	}

	var topOcc [4]struct{
		occurence int
		value int
	}
	for i := 1; i < 4; i++ {
		topOcc[i] = struct{
			occurence int
			value int
		}{-1, 0}
	}

	for val, occ := range occurences {
		topOcc[0] = struct{
			occurence int
			value int
		}{occ, val}

		for i := 1; i < 4; i++ {
			if topOcc[i].occurence == -1 || topOcc[i-1].occurence < topOcc[i].occurence {
				temp := topOcc[i]
				topOcc[i] = topOcc[i-1]
				topOcc[i-1] = temp
			}
		}
	}
	
	fmt.Println("Part2:", topOcc[3].value * topOcc[2].value * topOcc[1].value)
}