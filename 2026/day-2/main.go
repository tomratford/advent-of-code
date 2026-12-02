/*
Advent of code; Year YYYY, Day XX

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"os"
	"sort"
)

func main() {
	if len(os.Args) < 2 {
		fmt.Println("usage: go run main.go path/to/input.txt")
		return
	}

	input, err := os.ReadFile(os.Args[1])
	if err != nil {
		fmt.Println(err)
		return
	}

	p, err := Parse(string(input))
	if err != nil {
		fmt.Println(err)
		return
	}

	fmt.Println(Part1(p))
	fmt.Println(Part2(p))
}

// Structs and types

var MAPPING = map[rune]int{
	'r': 6,
	'o': 1,
	'y': 2,
	'g': 3,
	'b': 4,
	'v': 5,
}

// Solution for Part 1 of the challenge
func Part1(input []rune) int {
	rtn := 0
	for i := 0; i < len(input); i++ {
		var diff int
		if i == 0 {
			diff = MAPPING[input[i]] - 0
		} else {
			diff = MAPPING[input[i]] - MAPPING[input[i-1]]
		}
		if diff > 0 {
			rtn += diff
		} else if diff == 0 {
			rtn += 6
		} else if diff < 0 {
			rtn += 6 + diff
		}
	}
	return rtn
}

// Solution for Part 2 of the challenge
func Part2(input []rune) int {
	sort.Slice(input, func(i, j int) bool {
		return MAPPING[input[i]] > MAPPING[input[j]]
	})
	return Part1(input)
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]rune, error) {
	return []rune(input), nil
}
