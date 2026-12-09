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

	g, err := Parse(string(input))
	if err != nil {
		fmt.Println(err)
		return
	}

	fmt.Println(Part1(g))
	fmt.Println(Part2(g))
}

// Structs and types

const (
	U = iota
	D
	L
	R
)

var Vec = [4]image.Point{U: {0, -1}, D: {0, 1}, L: {-1, 0}, R: {1, 0}}
var Opposite = [4]int{U: D, D: U, L: R, R: L}

type Pipe struct {
	Sym  byte
	Dirs [2]int
}

var Pipes = []Pipe{
	{'|', [2]int{U, D}},
	{'-', [2]int{L, R}},
	{'F', [2]int{R, D}},
	{'7', [2]int{L, D}},
	{'L', [2]int{R, U}},
	{'J', [2]int{L, U}},
}

var Cost = map[byte]int{
	'|': 2, '-': 3, 'F': 5, '7': 7, 'L': 11, 'J': 13,
}

type Conn int

const (
	Unknown Conn = iota
	Yes
	No
)

type Link struct {
	From, To image.Point
}

type Grid struct {
	Rect   image.Rectangle
	Cells  [][]byte
	Banned map[Link]bool
}

func (g Grid) Clone() Grid {
	h := Grid{Rect: g.Rect, Banned: map[Link]bool{}}
	for i := range g.Cells {
		h.Cells = append(h.Cells, g.Cells[i])
	}
	for link := range g.Banned {
		h.Banned[link] = true
	}
	return h
}

func (g Grid) At(p image.Point) byte {
	return g.Cells[p.Y][p.X]
}

// Stop 2 cells from linking to each other
func (g Grid) Ban(a, b image.Point) {
	g.Banned[Link{a, b}] = true
	g.Banned[Link{b, a}] = true
}

func pipeDirs(sym byte) ([2]int, bool) {
	for _, p := range Pipes {
		if p.Sym == sym {
			return p.Dirs, true
		}
	}
	return [2]int{}, false
}

func connects(sym byte, d int) bool {
	dirs, ok := pipeDirs(sym)
	return ok && (dirs[0] == d || dirs[1] == d)
}

func (g Grid) Connection(p image.Point, d int) Conn {
	q := p.Add(Vec[d])
	switch {
	case !q.In(g.Rect), g.At(q) == '#', g.Banned[Link{p, q}]:
		return No
	case g.At(q) == '.':
		return Unknown
	case connects(g.At(q), d^1):
		return Yes
	default:
		return No
	}
}

func (g Grid) chainEnd(p image.Point, d int) image.Point {
	b := p.Add(Vec[d])
	for b.In(g.Rect) {
		dirs, ok := pipeDirs(g.At(b))
		if !ok {
			break
		}
		switch d ^ 1 {
		case dirs[0]:
			d = dirs[1]
		case dirs[1]:
			d = dirs[0]
		default:
			panic(fmt.Sprintf("chain broken at %v", b))
		}
		b = b.Add(Vec[d])
	}
	return b
}

func Solve(g Grid, part2 bool) {
	for changed := true; changed; {
		changed = false

		for y, row := range g.Cells {
			for x, cell := range row {
				if cell != '.' {
					continue
				}
				p := image.Pt(x, y)

				var conn [4]Conn
				yes := 0
				for d := range 4 {
					conn[d] = g.Connection(p, d)
					if conn[d] == Yes {
						yes++
					}
				}

				if part2 && yes == 1 {
					for d := range 4 {
						if conn[d] != Yes {
							continue
						}
						end := g.chainEnd(p, d)
						for e := range 4 {
							if p.Add(Vec[e]) == end && conn[e] == Unknown {
								g.Ban(p, end)
								conn[e] = No
							}
						}
					}
				}

				for _, pipe := range Pipes {
					if fits(pipe, conn) {
						row[x] = pipe.Sym
					}
				}

				if row[x] != '.' {
					changed = true
				}
			}
		}
	}
}

func fits(pipe Pipe, conn [4]Conn) bool {
	a, b := pipe.Dirs[0], pipe.Dirs[1]
	c, d := otherDirs(a, b)
	yy := conn[a] == Yes && conn[b] == Yes && conn[c] != Yes && conn[d] != Yes
	nn := conn[c] == No && conn[d] == No && conn[a] != No && conn[b] != No
	return yy || nn
}

func otherDirs(a, b int) (int, int) {
	var out []int
	for d := range 4 {
		if d != a && d != b {
			out = append(out, d)
		}
	}
	return out[0], out[1]
}

func Score(g Grid) int {
	total := 0
	for y, row := range g.Cells {
		for x, cell := range row {
			total += Cost[cell] * (1 + y + 1000*x)
		}
	}
	return total
}

func Part1(g Grid) int {
	h := g.Clone()
	Solve(h, false)
	return Score(h)
}

func Part2(g Grid) int {
	h := g.Clone()
	Solve(h, false)
	Solve(h, true)
	return Score(h)
}

func Parse(input string) (Grid, error) {
	lines := strings.Split(input, "\n")
	width := len(lines[0])

	g := Grid{Rect: image.Rect(0, 0, width, len(lines)), Banned: map[Link]bool{}}

	for _, line := range lines {
		g.Cells = append(g.Cells, []byte(line))
	}

	return g, nil
}
