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
	fmt.Println(Part2(p))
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

func manhattan(p1, p2 image.Point) int {
	xdiff := p1.X - p2.X
	ydiff := p1.Y - p2.Y
	if xdiff < 0 {
		xdiff = -xdiff
	}
	if ydiff < 0 {
		ydiff = -ydiff
	}
	return xdiff + ydiff
}

// Solution for Part 2 of the challenge
func Part2(input []image.Point) int {
	rtn := 0
	check := make(map[[4]image.Point]int)
	// naive brute force solution
	// try each point with a combination of every 4 others points
	// until sum(distances between points) is equal for all
	for i := 0; i < len(input); i++ {
		for j := i + 1; j < len(input); j++ {
			for k := j + 1; k < len(input); k++ {
				for l := k + 1; l < len(input); l++ {
					i_score := manhattan(input[i], input[j]) + manhattan(input[i], input[k]) + manhattan(input[i], input[l])
					j_score := manhattan(input[j], input[i]) + manhattan(input[j], input[k]) + manhattan(input[j], input[l])
					k_score := manhattan(input[k], input[i]) + manhattan(input[k], input[j]) + manhattan(input[k], input[l])
					l_score := manhattan(input[l], input[i]) + manhattan(input[l], input[j]) + manhattan(input[l], input[k])

					comb := [4]image.Point{input[i], input[j], input[k], input[l]}
					if _, ok := check[comb]; i_score == j_score && i_score == k_score && l_score == i_score && !ok {
						fmt.Println(input[i], input[j], input[k], input[l])
						check[comb]++
						rtn++
					}
				}
			}
		}
	}
	return rtn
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
