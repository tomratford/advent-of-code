/*
Advent of code; Year 2026, Day 01

Some notes on the challenge or solution here

usage:
   go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"os"
	"strings"
	"strconv"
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

/* Any structs required for the challenge go here */

// Solution for Part 1 of the challenge
func Part1(input []int) int {
	rtn := make(map[int]int)
	for _, i := range input {
		rtn[i]++
	}
	var kone, ktwo, kthree int
	var vone, vtwo, vthree int
	for k,v := range rtn {
		if v > vone {
			vthree = vtwo
			kthree = ktwo
			vtwo = vone
			ktwo = kone
			vone = v
			kone = k
		} else if v > vtwo {
			vthree = vtwo
			kthree = ktwo
			vtwo = v
			ktwo = k
		} else if v > vthree {
			vthree = v
			kthree = k
		}
	}
	return kone * ktwo * kthree
}

// Solution for Part 2 of the challenge
func Part2(input []int) int {
	rtn := make(map[int]int)
	for _, i := range input {
		rtn[i]++
	}	

	var kone, ktwo, kthree int
	vone := 999999
	vtwo := 999999
	vthree := 999999

	for k,v := range rtn {
		if v < vone {
			vthree = vtwo
			kthree = ktwo
			vtwo = vone
			ktwo = kone
			vone = v
			kone = k
		} else if v < vtwo {
			vthree = vtwo
			kthree = ktwo
			vtwo = v
			ktwo = k
		} else if v < vthree {
			vthree = v
			kthree = k
		}
	}
	return kone * ktwo * kthree
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]int, error) {
	lines := strings.Split(input, "\n")
	xs := make([]int, 0 , len(lines))

	for _, l := range lines {
		if l == "" {
			continue
		}
		i, err := strconv.Atoi(l)
		if err == nil {
			xs = append(xs, i)
		} else {
			return nil, err
		}
	}

	return xs, nil
}
