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
		b.WriteRune(m.Traces[image.Pt(i, 0)])
	}

	for j := 1; j <= y; j++ {
		b.WriteString("\n")
		for i := 0; i <= x; i++ {
			b.WriteRune(m.Traces[image.Pt(i, j)])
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

	x := m.Dim.X
	y := m.Dim.Y

	fmt.Println(m.Edges[image.Pt(5, 0)])

Loop:
	fmt.Println(m.String())
	fmt.Println("------------------------")
	for j := 0; j <= y; j++ {
		for i := 0; i <= x; i++ {
			t := image.Pt(i, j)
			if m.Traces[t] != '.' {
				continue
			}
			switch len(m.Edges[t]) {
			case 4:
				// check if posislbe to be connected to 2
				continue
			case 3:
				// only possible to be connected to 2
				// check degree of left and right
				l := m.Traces[t.Add(LEFT)]
				r := m.Traces[t.Add(RIGHT)]
				u := m.Traces[t.Add(UP)]
				d := m.Traces[t.Add(DOWN)]
				if (l == 'L' || l == '-' || l == 'F') && (d == '|' || d == 'J' || d == 'L') {
					m.Traces[t] = '7'
					for k, v := range m.Edges[t.Add(RIGHT)] {
						if v.Eq(LEFT) {
							m.Edges[t.Add(RIGHT)] = append(m.Edges[t.Add(RIGHT)][:k], m.Edges[t.Add(RIGHT)][k+1:]...)
						}
					}
					for k, v := range m.Edges[t.Add(UP)] {
						if v.Eq(DOWN) {
							m.Edges[t.Add(UP)] = append(m.Edges[t.Add(UP)][:k], m.Edges[t.Add(UP)][k+1:]...)
						}
					}
					goto Loop
				}
				if (l == 'L' || l == '-' || l == 'F') && (u == '|' || u == '7' || u == 'F') {
					m.Traces[t] = 'J'
					for k, v := range m.Edges[t.Add(RIGHT)] {
						if v.Eq(LEFT) {
							m.Edges[t.Add(RIGHT)] = append(m.Edges[t.Add(RIGHT)][:k], m.Edges[t.Add(RIGHT)][k+1:]...)
						}
					}
					for k, v := range m.Edges[t.Add(DOWN)] {
						if v.Eq(UP) {
							m.Edges[t.Add(DOWN)] = append(m.Edges[t.Add(DOWN)][:k], m.Edges[t.Add(DOWN)][k+1:]...)
						}
					}
					goto Loop
				}
				if (l == '-' || l == 'F' || l == 'L') && (r == '-' || r == '7' || r == 'J') {
					m.Traces[t] = '-'
					goto Loop
				}
				if (u == '|' || u == 'F' || u == '7') && (d == '|' || d == 'L' || d == 'J') {
					m.Traces[t] = '|'
					goto Loop
				}
				continue
			case 2:
				// Perfect size
				s := image.Pt(0, 0)
				for _, p := range m.Edges[t] {
					s = s.Add(p)
				}
				if s.X == 0 && s.Y == 0 {
					// straight line
					if p := m.Edges[t][0]; p.Eq(LEFT) || p.Eq(RIGHT) {
						m.Traces[t] = '-'
					} else {
						m.Traces[t] = '|'
					}
				} else {
					if s.X == 1 && s.Y == 1 { // down right
						m.Traces[t] = 'F'
					} else if s.X == 1 && s.Y == -1 { // up right
						m.Traces[t] = 'L'
					} else if s.X == -1 && s.Y == 1 { // down left
						m.Traces[t] = '7'
					} else { // up left
						m.Traces[t] = 'J'
					}
				}
				goto Loop
			case 1:
				// Don't think this is possible
				panic("not possible?")
			case 0:
				// this is #
				continue
			}
		}
	}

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
		rtn[image.Pt(i, j)] = p
		i++
	}

	edges := make(map[image.Point][]image.Point)

	inBounds := func(p image.Point) bool {
		return p.X >= 0 && p.Y >= 0 && p.X <= i-1 && p.Y <= j
	}

	for k, v := range rtn {
		edges[k] = make([]image.Point, 0, 4)
		if v == '#' {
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
