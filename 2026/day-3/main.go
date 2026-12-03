/*
Advent of code; Year 2026, Day 3

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"image"
	"os"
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
}

// Structs and types

/* Any structs required for the challenge go here */

// Solution for Part 1 of the challenge
func Part1(input []image.Point) int {
	rtn := 0
	// The idea is to grow downwards diagonally right
	// if we find a point, check the other corners exist
	// if they do, we have a rectangle
	// continue until off the page
	for _, p := range input {
		for q := p; q.X <= BOUNDS.X && q.Y <= BOUNDS.Y; q = q.Add(image.Pt(1, 1)) {
			if p.Eq(q) {
				continue
			}
			if _, ok := TREES[q]; ok {
				tr := image.Pt(q.X, p.Y)
				bl := image.Pt(p.X, q.Y)
				_, ok1 := TREES[tr]
				_, ok2 := TREES[bl]
				if ok1 && ok2 {
					//fmt.Println(p, tr, bl, q)
					rtn++
				}
			}
		}
	}
	return rtn
}

// Solution for Part 2 of the challenge
func Part2(input string) int {
	return 1
}

var TREES = make(map[image.Point]int)
var BOUNDS image.Point

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]image.Point, error) {
	rtn := make([]image.Point, 0, len(input)/2)
	i := 0
	j := 0
	for _, r := range input {
		if r == '#' {
			TREES[image.Pt(i, j)]++
			rtn = append(rtn, image.Pt(i, j))
		}
		i++
		if r == '\n' {
			BOUNDS = image.Pt(i, j)
			i = 0
			j++
		}
	}
	return rtn, nil
}
