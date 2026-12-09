/*
Advent of code; Year YYYY, Day XX

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"image"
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
}

// Structs and types

var UP = image.Pt(0, -1)
var DOWN = image.Pt(0, 1)
var LEFT = image.Pt(-1, 0)
var RIGHT = image.Pt(1, 0)

type Mainboard struct {
	Traces map[image.Point]rune
	Edges  map[image.Point][]image.Point
	Dim    image.Point
}

func (m *Mainboard) String() string {
	x := m.Dim.X
	y := m.Dim.Y

	var b strings.Builder

	for i := 0; i <= x; i++ {
		v, ok := m.Traces[image.Pt(i, 0)]
		if !ok {
			b.WriteRune('.')
		} else {
			b.WriteRune(v)
		}
	}

	for j := 1; j <= y; j++ {
		b.WriteString("\n")
		for i := 0; i <= x; i++ {
			v, ok := m.Traces[image.Pt(i, j)]
			if !ok {
				b.WriteRune('.')
			} else {
				b.WriteRune(v)
			}
		}
	}

	return b.String()
}

func (m *Mainboard) Score() int {
	x := m.Dim.X
	y := m.Dim.Y

	rtn := 0

	scoreMap := map[rune]int{
		'#': 0,
		'.': 0,
		'|': 2,
		'-': 3,
		'F': 5,
		'7': 7,
		'L': 11,
		'J': 13,
	}

	for i := 0; i <= x; i++ {
		for j := 0; j <= y; j++ {
			r := m.Traces[image.Pt(i, j)]
			rtn += scoreMap[r] * (1 + (i * 1000) + j)
		}
	}
	return rtn
}

// Solution for Part 1 of the challenge
func Part1(input Mainboard) int {
	copy1 := make(map[image.Point]rune)
	for k, v := range input.Traces {
		copy1[k] = v
	}

	copy2 := make(map[image.Point][]image.Point)
	for k, v := range input.Edges {
		copy2[k] = make([]image.Point, 0, len(v))
		for _, p := range v {
			copy2[k] = append(copy2[k], p)
		}
	}
	m := Mainboard{
		Traces: copy1,
		Edges:  copy2,
		Dim:    input.Dim,
	}

	fmt.Println(m.String())
	fmt.Println("-------------")

	points := make(map[image.Point][]image.Point)
	for k, v := range m.Edges {
		for _, e := range v {
			if _, ok := points[k.Add(e)]; ok {
				points[k.Add(e)] = append(points[k.Add(e)], e)
			}
		}
	}

	for p, v := range points {
		if _, ok := m.Traces[p]; ok {
			continue
		}
		t := image.Pt(0, 0)
		for _, e := range v {
			t = t.Add(e)
		}
		if t.Eq(image.Pt(0, 0)) && len(v) != 0 {
			// staight line
			if v[0].X == 0 {
				m.Traces[p] = '|'
				m.Edges[p] = []image.Point{UP, DOWN}
			} else {
				m.Traces[p] = '-'
				m.Edges[p] = []image.Point{LEFT, RIGHT}
			}
		} else if t.Eq(image.Pt(-1, -1)) {
			m.Traces[p] = 'F'
			m.Edges[p] = []image.Point{DOWN, RIGHT}
		} else if t.Eq(image.Pt(1, -1)) {
			m.Traces[p] = '7'
			m.Edges[p] = []image.Point{DOWN, LEFT}
		} else if t.Eq(image.Pt(-1, 1)) {
			m.Traces[p] = 'L'
			m.Edges[p] = []image.Point{UP, RIGHT}
		} else if t.Eq(image.Pt(1, 1)) {
			m.Traces[p] = 'J'
			m.Edges[p] = []image.Point{UP, LEFT}
		}
	}

	fmt.Println(m.String())

	return 1
}

// Solution for Part 2 of the challenge
func Part2(input string) int {
	return 1
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) (Mainboard, error) {
	rtn := make(map[image.Point]rune)
	i := 0
	j := 0
	for _, p := range input {
		if p == '\n' {
			j++
			i = 0
			continue
		}
		if p != '.' {
			rtn[image.Pt(i, j)] = p
		}
		i++
	}

	edges := make(map[image.Point][]image.Point)

	inBounds := func(p image.Point) bool {
		return p.X >= 0 && p.Y >= 0 && p.X <= i-1 && p.Y <= j
	}

	for k, v := range rtn {
		edges[k] = make([]image.Point, 0, 4)
		if v == '#' || v == '.' {
			continue
		}
		if t := k.Add(UP); inBounds(t) && rtn[t] != '#' && rtn[t] != 'L' && rtn[t] != 'J' && rtn[t] != '-' {
			edges[k] = append(edges[k], UP)
		}
		if t := k.Add(DOWN); inBounds(t) && rtn[t] != '#' && rtn[t] != 'F' && rtn[t] != '7' && rtn[t] != '-' {
			edges[k] = append(edges[k], DOWN)
		}
		if t := k.Add(LEFT); inBounds(t) && rtn[t] != '#' && rtn[t] != 'J' && rtn[t] != '7' && rtn[t] != '|' {
			edges[k] = append(edges[k], LEFT)
		}
		if t := k.Add(RIGHT); inBounds(t) && rtn[t] != '#' && rtn[t] != 'F' && rtn[t] != 'L' && rtn[t] != '|' {
			edges[k] = append(edges[k], RIGHT)
		}
	}

	return Mainboard{rtn, edges, image.Pt(i-1, j)}, nil
}
