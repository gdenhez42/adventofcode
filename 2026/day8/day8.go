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
	seed := bytes.Split(lines[0], []byte(": "))[1]
	start, err := strconv.Atoi(string(bytes.Split(lines[1], []byte(": "))[1]))
	if err != nil {
		panic(err)
	}
	length, err := strconv.Atoi(string(bytes.Split(lines[2], []byte(": "))[1]))
	if err != nil {
		panic(err)
	}

	lengthNeeded := start + length
	for i := 0; len(seed) < lengthNeeded; i++ {
		idx1 := i
		idx2 := i + (i + 1)
		for j := idx2 - 1; j >= idx1; j-- {
			seed = append(seed, seed[j])
		}
	}

	fmt.Println("Part1", string(seed[start-1:start-1+length]))
}

func part2() {
	dat, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}
	lines := bytes.Split(dat, []byte("\r\n"))
	seed := bytes.Split(lines[0], []byte(": "))[1]
	start, err := strconv.Atoi(string(bytes.Split(lines[1], []byte(": "))[1]))
	if err != nil {
		panic(err)
	}
	start += 100000000000000
	length, err := strconv.Atoi(string(bytes.Split(lines[2], []byte(": "))[1]))
	if err != nil {
		panic(err)
	}

	passwd := []byte{}
	for i := 0; i < length; i++ {
		index := start - 1 + i
		for index >= len(seed) {
			extra := index - len(seed)
			iter := int((math.Sqrt(float64(1 + 8*extra)) - 1) / 2)
			delta := iter - (extra - (iter*(iter + 1)/2))
			index = iter + delta
		}
		passwd = append(passwd, seed[index])
	}
	fmt.Println("Part2", string(passwd))
}