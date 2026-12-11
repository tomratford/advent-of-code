/*
Advent of code; Year YYYY, Day XX

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"os"
	"slices"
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

	p2, err := Parse2(string(input))
	if err != nil {
		fmt.Println(err)
		return
	}

	fmt.Println(Part2(p2))
}

// Structs and types

type Instruction func(int) int

func makeInstruction(s string) Instruction {
	// + & acc on lhs
	var x int
	_, err := fmt.Sscanf(s, "acc = acc + %d", &x)
	if err == nil {
		return func(i int) int {
			return i + x
		}
	}
	// - && acc on rhs
	_, err = fmt.Sscanf(s, "acc = %d - acc", &x)
	if err == nil {
		return func(i int) int {
			return x - i
		}
	} else {
		panic(fmt.Sprintf("cannot parse instruction %q", s))
		return nil
	}
}

func makeIfInstruction(s, i string) Instruction {
	inst := makeInstruction(s)
	// <
	var x int
	_, err := fmt.Sscanf(i, "if acc < %d", &x)
	if err == nil {
		return func(i int) int {
			if i < x {
				return inst(i)
			} else {
				return i
			}
		}
	}
	// >
	_, err = fmt.Sscanf(i, "if acc > %d", &x)
	if err == nil {
		return func(i int) int {
			if i > x {
				return inst(i)
			} else {
				return i
			}
		}
	} else {
		panic(fmt.Sprintf("cannot parse if instruction %q", i))
	}
}

type Range struct {
	l, u int
}

func NewRange(x0, x1 int) Range {
	if x0 <= x1 {
		return Range{x0, x1}
	} else {
		return Range{x1, x0}
	}
}

func (r *Range) String() string {
	return fmt.Sprintf("(%d-%d)", r.l, r.u)
}

func (r *Range) Len() int {
	return r.u - r.l + 1
}

func Collapse(x, y Range) (Range, *Range) {
	lo, up := 0, 0
	if x.u >= y.l || x.u+1 == y.l {
		lo = min(x.l, y.l)
		up = max(x.u, y.u)
		return NewRange(lo, up), nil
	} else {
		return x, &y
	}
}

func CollapseSlice(rs []Range) []Range {
	new := make([]Range, 0, len(rs))
	for _, r := range rs {
		new = append(new, NewRange(r.l, r.u))
	}

	slices.SortFunc(new, func(a, b Range) int {
		if a.l < b.l {
			return -1
		} else if a.l == b.l {
			if a.u < b.u {
				return -1
			} else if a.u == b.u {
				return 0
			} else {
				return 1
			}
		} else {
			return 1
		}
	})

	rtn := make([]Range, 0, len(new))
	rtn = append(rtn, new[0])
	j := 0
	for i := 1; i < len(new); i++ {
		a, b := Collapse(rtn[j], new[i])
		if b == nil {
			rtn[j] = a
		} else {
			rtn = append(rtn, *b)
			j++
		}
	}
	return rtn
}

type RevInstruction func(Range) []Range

func makeRevInstruction(s string) RevInstruction {
	// + & acc on lhs
	var x int
	_, err := fmt.Sscanf(s, "acc = acc + %d", &x)
	if err == nil {
		return func(r Range) []Range {
			return []Range{NewRange(r.l-x, r.u-x)}
		}
	}
	// - && acc on rhs
	_, err = fmt.Sscanf(s, "acc = %d - acc", &x)
	if err == nil {
		return func(r Range) []Range {
			return []Range{NewRange(x-r.l, x-r.u)}
		}
	} else {
		panic(fmt.Sprintf("cannot parse instruction %q", s))
		return nil
	}
}

func makeRevIfInstruction(s, i string) RevInstruction {
	inst := makeRevInstruction(s)
	// <
	var x int
	_, err := fmt.Sscanf(i, "if acc < %d", &x)
	if err == nil {
		return func(r Range) []Range {
			rtn := make([]Range, 0)

			if r.l < x && r.u >= x {
				r1 := NewRange(r.l, x)
				r2 := NewRange(x, r.u)
				rtn = append(rtn, r2)

				t := inst(r1)[0]
				if t.u < x {
					rtn = append(rtn, t)
				} else if t.l < x {
					rtn = append(rtn, NewRange(t.l, x-1))
				}

				u := inst(r2)[0]
				if u.u < x {
					rtn = append(rtn, u)
				} else if u.l < x {
					rtn = append(rtn, NewRange(u.l, x-1))
				}
			} else {
				if r.l >= x {
					rtn = append(rtn, r)
				}
				t := inst(r)[0]
				if t.u < x {
					rtn = append(rtn, t)
				} else if t.l < x {
					rtn = append(rtn, NewRange(t.l, x-1))
				}
			}
			return rtn
		}
	}
	// >
	_, err = fmt.Sscanf(i, "if acc > %d", &x)
	if err == nil {
		return func(r Range) []Range {
			rtn := make([]Range, 0)

			// there's a gap in the middle of the range
			if r.l <= x && r.u > x {
				r1 := NewRange(r.l, x)
				r2 := NewRange(x, r.u)
				rtn = append(rtn, r1)

				t := inst(r2)[0]
				if t.l > x {
					rtn = append(rtn, t)
				} else if t.u > x {
					rtn = append(rtn, NewRange(x+1, t.u))
				}
				u := inst(r1)[0]
				if u.l > x {
					rtn = append(rtn, u)
				} else if u.u > x {
					rtn = append(rtn, NewRange(x+1, u.u))
				}
			} else {
				if r.l <= x {
					rtn = append(rtn, r)
				}
				t := inst(r)[0]
				if t.l > x {
					rtn = append(rtn, t)
				} else if t.u > x {
					rtn = append(rtn, NewRange(x+1, t.u))
				}
			}
			return rtn
		}
	} else {
		panic(fmt.Sprintf("cannot parse if instruction %q", i))
	}
}

// Solution for Part 1 of the challenge
func Part1(input []Instruction) int {
	x := 2026
	for _, inst := range input {
		x = inst(x)
	}
	return x
}

// Solution for Part 2 of the challenge
func Part2(input []RevInstruction) int {
	x := []Range{Range{2026, 2026}}
	for _, inst := range input {
		new_x := make([]Range, 0, 2*len(x))
		for _, i := range x {
			//fmt.Println("x:", x, "inst(i)", inst(i))
			new_x = append(new_x, inst(i)...)
		}
		x = CollapseSlice(new_x)
	}
	rtn := 0
	for _, x := range x {
		rtn += x.Len()
	}
	return rtn
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]Instruction, error) {
	lines := strings.Split(input, "\n")
	rtn := make([]Instruction, 0, len(lines))
	for _, l := range lines {
		i := strings.Index(l, "if")
		if i == -1 {
			rtn = append(rtn, makeInstruction(l))
		} else {
			rtn = append(rtn, makeIfInstruction(l[:i-1], l[i:]))
		}
	}
	return rtn, nil
}

func Parse2(input string) ([]RevInstruction, error) {
	lines := strings.Split(input, "\n")
	rtn := make([]RevInstruction, 0, len(lines))
	slices.Reverse(lines) // So we don't have to do this in other programs
	for _, l := range lines {
		i := strings.Index(l, "if")
		if i == -1 {
			rtn = append(rtn, makeRevInstruction(l))
		} else {
			rtn = append(rtn, makeRevIfInstruction(l[:i-1], l[i:]))
		}
	}
	return rtn, nil
}
