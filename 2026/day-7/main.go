/*
Advent of code; Year 2026, Day 07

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

	err = Parse(string(input))
	if err != nil {
		fmt.Println(err)
		return
	}

	fmt.Println(Part1())
	fmt.Println(Part2())
}

// Structs and types

var LOCATION_MAP = make(map[string]image.Point)
var LOCATIONS = make(map[string]Coord)

type Coord interface {
	Key() string
	At() image.Point
}

type Definite struct {
	key   string
	coord image.Point
}

func (d *Definite) Key() string {
	return (*d).key
}

func (d *Definite) At() image.Point {
	LOCATION_MAP[d.key] = d.coord
	return (*d).coord
}

type Transformation struct {
	key    string
	origin string
	move   image.Point
}

func (t *Transformation) Key() string {
	return (*t).key
}

func (t *Transformation) At() image.Point {
	if v, ok := LOCATION_MAP[t.key]; ok {
		return v
	} else {
		return LOCATIONS[t.origin].At().Add(t.move)
	}
}

type Inbetween struct {
	key  string
	a, b string
}

func (i *Inbetween) Key() string {
	return (*i).key
}

func (i *Inbetween) At() image.Point {
	if v, ok := LOCATION_MAP[i.key]; ok {
		return v
	} else {
		return LOCATIONS[i.a].At().Add(LOCATIONS[i.b].At()).Div(2)
	}
}

type End struct {
	key   string
	other string
	mid   string
}

func (x *End) Key() string {
	return (*x).key
}

func (x *End) At() image.Point {
	return LOCATIONS[x.mid].At().Mul(2).Sub(LOCATIONS[x.other].At())
}

/* Any structs required for the challenge go here */

// Solution for Part 1 of the challenge
func Part1() image.Point {
	return LOCATIONS["SHOVEL"].At()
}

// Solution for Part 2 of the challenge
func Part2() image.Point {
	return LOCATIONS["X"].At()
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) error {
	lines := strings.Split(input, "\n")

	// Sort so we do all the betweens (which may be replaced) first etc...
	slices.SortFunc(lines, func(a, b string) int {
		as := strings.Split(a, " ")
		bs := strings.Split(b, " ")
		if as[2] == bs[2] {
			return 0
		}
		if as[2] == "between" {
			return -1
		}
		if bs[2] == "between" {
			return 1
		}
		if as[2] == "at" {
			return 1
		}
		if bs[2] == "at" {
			return -1
		}
		return 0
	})

	keys := make([]string, 0, len(lines))
	for _, l := range lines {
		if l == "\n" {
			continue
		}
		keys = append(keys, strings.Split(l, " ")[0])
	}

	for _, l := range lines {
		if l == "\n" {
			continue
		}
		var key, origin, a, b string
		var coord_x, coord_y int
		_, err := fmt.Sscanf(l, "%s is at %d,%d", &key, &coord_x, &coord_y)
		if err == nil {
			LOCATIONS[key] = &Definite{
				key:   key,
				coord: image.Pt(coord_x, coord_y),
			}
		} else {
			_, err := fmt.Sscanf(l, "%s is %d,%d from %s", &key, &coord_x, &coord_y, &origin)
			if err == nil {
				LOCATIONS[key] = &Transformation{
					key:    key,
					origin: origin,
					move:   image.Pt(coord_x, coord_y),
				}
			} else {
				_, err := fmt.Sscanf(l, "%s is between %s and %s", &key, &a, &b)
				if err == nil {
					if slices.Index(keys, b) == -1 {
						LOCATIONS[b] = &End{
							key:   b,
							other: a,
							mid:   key,
						}
					}
					if slices.Index(keys, a) == -1 {
						LOCATIONS[a] = &End{
							key:   a,
							other: b,
							mid:   key,
						}
					}
					LOCATIONS[key] = &Inbetween{
						key: key,
						a:   a,
						b:   b,
					}
				} else {
					panic("no way to parse")
				}
			}
		}
	}
	return nil
}
