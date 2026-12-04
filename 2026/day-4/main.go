/*
Advent of code; Year 2026, Day 04

Part1:
OK so there's an element of detecting loops here,
we could split each line into groups and compare,
? vs anything is fine?

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"os"
	"strings"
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
	//fmt.Println(Part1([]string{"roygbv"}))
}

// Structs and types

/* Any structs required for the challenge go here */

func Partition(s string, n int) []string {
	rtn := make([]string, 0, (len(s)/n)+1)
	if n == 1 {
		return strings.Split(s, "")
	}
	for i := 0; i < len(s); i += n {
		if i+n > len(s) {
			rtn = append(rtn, s[i:])
		} else {
			rtn = append(rtn, s[i:i+n])
		}
	}

	return rtn
}

func ComparePartition(ws []string) bool {
	temp := ws[0]
	for i := 0; i < len(temp); i++ {
		comp := temp[i]
		for _, w := range ws {
			if i >= len(w) {
				continue
			}
			if !(w[i] == comp || w[i] == '?' || comp == '?') {
				return false
			}
			if comp == '?' && w[i] != '?' {
				comp = w[i]
			}
		}
	}
	return true
}

// Solution for Part 1 of the challenge
func Part1(input []string) int {
	rtn := 0
	for _, ls := range input {
		for i := 1; i < len(ls); i++ {
			ps := Partition(ls, i)
			if ComparePartition(ps) {
				rtn += i
				break
			}
			if i+1 == len(ls) {
				rtn += i + 1
			}
		}
	}
	return rtn
}

// Solution for Part 2 of the challenge
func Part2(input []string) int {
	return Part1([]string{strings.Join(input, "")})
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]string, error) {
	return strings.Split(input, "\n"), nil
}
