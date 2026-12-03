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
	"slices"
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

// Solution for Part 2 of the challenge
func Part2(input []image.Point) int {
	rtn := 0
	check := make(map[[4]image.Point]int)
	// naive brute force solution
	// try every combination of 4 points
	// for each point, get it's distance from the other 3 points
	// the sum of two lowest should match the sum of the two lowest for every other point
	for i := 0; i < len(input); i++ {
		for j := i + 1; j < len(input); j++ {
			if input[i].Y == input[j].Y || input[i].X == input[j].X {
				continue // covered by p1
			}
			diff := input[j].Sub(input[i])
			op3 := image.Pt(-diff.Y, diff.X)
			p3 := input[j].Add(op3)
			if _, ok := TREES[p3]; !ok {
				continue
			}
			p4 := p3.Add(image.Pt(-op3.Y, op3.X))
			if _, ok := TREES[p4]; !ok {
				continue
			}

			sl := []image.Point{input[i], input[j], p3, p4}
			slices.SortFunc(sl, func(a, b image.Point) int {
				if a.X < b.X {
					return -1
				}
				if a.X == b.X && a.Y < b.Y {
					return -1
				}
				if a.X == b.X {
					return 0
				}
				return 1
			})

			arr := [4]image.Point{sl[0], sl[1], sl[2], sl[3]}

			if _, ok := check[arr]; !ok {
				check[arr]++
				rtn++
			}
		}
	}
	return rtn + Part1(input)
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
