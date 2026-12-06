/*
Advent of code; Year 2026, Day 06

The "middle" of the grid is the point that is,
D distance from 4 other points (the corners).
Corners are only connected on 2 edges.

Probably easiest to just pick a random-ish point,
and then calculate the full distance matrix from every other point,
and then do those checks as mentioned.

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"image"
	"math"
	"os"
	"slices"
	"strconv"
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

	Wiremap := make(map[int][]int)
	for _, w := range p {
		if _, ok := Wiremap[w.A]; ok {
			if slices.Index(Wiremap[w.A], w.B) == -1 {
				Wiremap[w.A] = append(Wiremap[w.A], w.B)
			}
		} else {
			Wiremap[w.A] = make([]int, 0)
			Wiremap[w.A] = append(Wiremap[w.A], w.B)
		}

		if _, ok := Wiremap[w.B]; ok {
			if slices.Index(Wiremap[w.B], w.A) == -1 {
				Wiremap[w.B] = append(Wiremap[w.B], w.A)
			}
		} else {
			Wiremap[w.B] = make([]int, 0)
			Wiremap[w.B] = append(Wiremap[w.B], w.A)
		}
	}

	fmt.Println(Part1(Wiremap))
	Part2(Wiremap)
}

// Structs and types

type Wire struct {
	A, B int
}

// 1-4 eq to 4-1
func (w *Wire) Eq(v *Wire) bool {
	return (w.A == v.A && w.B == v.B) || (w.A == v.B && w.B == v.A)
}

func TravelD(start, distance int, wiremap map[int][]int) []int {
	visited := make(map[int]int)
	visited[start]++

	x := wiremap[start]
	for i := 1; i < distance; i++ {
		new_x := make([]int, 0, len(x)*4)
		for _, a := range x {
			visited[a]++
			for _, b := range wiremap[a] {
				if _, ok := visited[b]; !ok {
					if slices.Index(new_x, b) == -1 {
						new_x = append(new_x, b)
					}
				}
			}
		}
		x = new_x
	}
	return x
}

// Solution for Part 1 of the challenge
func Part1(input map[int][]int) int {
	D := int(math.Sqrt(float64(len(input))))

	corners := make([]int, 0, 4)
	for k, v := range input {
		if len(v) == 2 {
			corners = append(corners, k)
		}
	}

	counts := make(map[int]int)
	for _, c := range corners {
		for _, d := range TravelD(c, D-1, input) {
			counts[d]++
		}
	}

	for k, v := range counts {
		if v == 4 {
			return k
		}
	}

	return 0
}

func Distance(a, b int, wires map[int][]int) int {
	// a will be 1,2,3
	// b will be 2026 or the midpoint
	// this should return the steps to go from A to B, which then we can apply to the coords?
	// there will likely be different values per image, but if we then rotate around the middle?

	visited := make(map[int]int)
	visited[a]++
	x := wires[a]
	d := 1
	for len(x) > 0 {
		new_x := make([]int, 0)
		for _, w := range x {
			if w == b {
				return d
			}
			visited[w]++

			for _, y := range wires[w] {
				if _, ok := visited[y]; ok {
					continue
				}
				if slices.Index(new_x, y) == -1 {
					new_x = append(new_x, y)
				}
			}
		}
		x = new_x
		d++
	}

	return 0
}

// Solution for Part 2 of the challenge
func Part2(input map[int][]int) {
	desired := make(map[int]image.Point)
	desired[1] = image.Pt(47, 30)
	desired[2] = image.Pt(29, 59)
	desired[3] = image.Pt(56, 35)

	// middle := 1676

	fmt.Println("0,0-1", desired[1].X+desired[1].Y)
	fmt.Println("0,0-2", desired[2].X+desired[2].Y)
	fmt.Println("0,0-3", desired[3].X+desired[3].Y)

	// fmt.Println("1-2", Distance(1, 2, input))
	// fmt.Println("2-3", Distance(2, 3, input))
	// fmt.Println("3-1", Distance(3, 1, input))

	// fmt.Println("1-mid", Distance(1, middle, input))
	// fmt.Println("2-mid", Distance(2, middle, input))
	// fmt.Println("3-mid", Distance(3, middle, input))

	// fmt.Println("1-2026", Distance(1, 2026, input))
	// fmt.Println("2-2026", Distance(2, 2026, input))
	// fmt.Println("3-2026", Distance(3, 2026, input))

	// fmt.Println("mid-2026", Distance(middle, 2026, input))

	corners := make([]int, 0, 4)
	for k, v := range input {
		if len(v) == 2 {
			corners = append(corners, k)
		}
	}
	slices.Sort(corners)

	//fmt.Println("c1-c2", Distance(corners[0], corners[1], input))
	//fmt.Println("c1-c3", Distance(corners[0], corners[2], input))
	// so we know C1 is next to C2 and C3.

	// try corners (manually) until we get the right offset.
	// from (0,0), 1,2,3 have distance 77, 88, 91 resp.
	// so we want a corner which respecs this difference (0,+11,+14)
	fmt.Println("c3-1", Distance(corners[2], 1, input))
	fmt.Println("c3-2", Distance(corners[2], 2, input))
	fmt.Println("c3-3", Distance(corners[2], 3, input))
	// so now we know C3 is the correct top left corner, but is it offset wrong, it is 46 points off (0,0)

	// get all possible C3 points
	candidate_c3s := make([]image.Point, 0)
	for i := 0; i < 60; i++ {
		for j := 0; j < 60; j++ {
			a := image.Pt(i, j)
			if t := a.Sub(desired[1]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 31 {
				continue
			}
			if t := a.Sub(desired[2]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 42 {
				continue
			}
			if t := a.Sub(desired[3]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 45 {
				continue
			}
			candidate_c3s = append(candidate_c3s, a)
		}
	}

	fmt.Println("c3-2026", Distance(corners[2], 2026, input))
	for i := 0; i < 60; i++ {
		for j := 0; j < 60; j++ {
			a := image.Pt(i, j)
			if t := a.Sub(desired[1]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 31 {
				continue
			}
			if t := a.Sub(desired[2]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 16 {
				continue
			}
			if t := a.Sub(desired[3]); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) != 35 {
				continue
			}
			for _, c := range candidate_c3s {
				// try c3 candidate values until we find one that satisfies the distance from c3 as well
				if t := a.Sub(c); int(math.Abs(float64(t.X))+math.Abs(float64(t.Y))) == 44 {
					fmt.Println(a, int(math.Abs(float64(a.X))+math.Abs(float64(a.Y))))
					break
				}
			}
		}
	}
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]Wire, error) {
	lines := strings.Split(input, "\n")
	rtn := make([]Wire, 0, strings.Count(input, ",")+strings.Count(input, "\n"))
	for _, l := range lines {
		if l == "\n" {
			continue
		}
		sp := strings.Split(l, "-")
		lhs, err := strconv.Atoi(sp[0])
		if err != nil {
			return []Wire{}, err
		}
		rhs := strings.Split(sp[1], ",")
		for _, r := range rhs {
			x, err := strconv.Atoi(r)
			if err != nil {
				return []Wire{}, err
			}
			rtn = append(rtn, Wire{lhs, x})
		}
	}
	return rtn, nil
}
