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

type Mainboard struct {
	Traces map[image.Point]rune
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
	copy := make(map[image.Point]rune)
	for k, v := range input.Traces {
		copy[k] = v
	}
	m := Mainboard{
		Traces: copy,
		Dim:    input.Dim,
	}

	x := m.Dim.X
	y := m.Dim.Y

	up := image.Pt(0, -1)
	down := image.Pt(0, 1)
	left := image.Pt(-1, 0)
	right := image.Pt(1, 0)

Loop:
	fmt.Println(m.String())
	fmt.Println("------------------------")
	for j := 0; j <= y; j++ {
		for i := 0; i <= x; i++ {
			t := image.Pt(i, j)
			if v := m.Traces[t]; v == '.' {
				v_up, ok_up := m.Traces[t.Add(up)]
				v_down, ok_down := m.Traces[t.Add(down)]
				v_left, ok_left := m.Traces[t.Add(left)]
				v_right, ok_right := m.Traces[t.Add(right)]

				blocked_up := !ok_up || v_up != '.'
				blocked_down := !ok_down || v_down != '.'
				blocked_left := !ok_left || v_left != '.'
				blocked_right := !ok_right || v_right != '.'

				switch {
				case blocked_up && blocked_down && blocked_left && blocked_right:
					continue // lets hope this doesn't happen
				case blocked_up && blocked_down && blocked_left:

				case blocked_up && blocked_down && blocked_right:

				case blocked_up && blocked_left && blocked_right:

				case blocked_down && blocked_right && blocked_left:

				case blocked_up && blocked_down:
					if v_up != '#' && v_up != 0 && v_down != '#' && v_down != 0 {
						if (v_up == '7' || v_up == 'F' || v_up == '|') && (v_down == 'J' || v_down == 'L' || v_down == '|') {
							m.Traces[t] = '|'
							goto Loop
						}
					}
				case blocked_left && blocked_right:
					if v_left != '#' && v_left != 0 && v_right != '#' && v_right != 0 {
						m.Traces[t] = '-'
						goto Loop
					}
				case blocked_up && blocked_left:
					if (v_up == '#' || v_up == 0) && (v_left == '#' || v_left == 0) {
						m.Traces[t] = 'F'
						goto Loop
					}
				case blocked_up && blocked_right:
					if (v_up == '#' || v_up == 0) && (v_right == '#' || v_right == 0) {
						m.Traces[t] = '7'
						goto Loop
					}
				case blocked_down && blocked_left:
					if (v_down == '#' || v_down == 0) && (v_left == '#' || v_left == 0) {
						m.Traces[t] = 'L'
						goto Loop
					}
				case blocked_down && blocked_right:
					if (v_down == '#' || v_down == 0) && (v_right == '#' || v_right == 0) {
						m.Traces[t] = 'J'
						goto Loop
					}
				}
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
	return Mainboard{rtn, image.Pt(i, j)}, nil
}
