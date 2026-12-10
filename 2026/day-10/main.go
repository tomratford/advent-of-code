/*
Advent of code; Year 2026, Day 10

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"container/heap"
	"fmt"
	"image"
	"math"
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
	fmt.Println(Part2(p))
}

// Structs and types

var LEFT = image.Point{1, 0}
var RIGHT = image.Point{-1, 0}
var DOWN = image.Point{0, 1}
var UP = image.Point{0, -1}

var BOUNDS image.Rectangle

func Dijkstra(graph map[image.Point]int, source image.Point, target image.Point) (map[image.Point]int, map[image.Point]image.Point) {

	dist := make(map[image.Point]int, len(graph))
	prev := make(map[image.Point]image.Point, len(graph))

	Q := make([]image.Point, 0, len(graph))

	for v := range graph {
		dist[v] = 999_999_999
		Q = append(Q, v)
	}
	dist[source] = 0

	for len(Q) > 0 {

		// u ← vertex in Q with minimum dist[u]
		var u image.Point
		mindist := -1
		for _, k := range Q {
			v, ok := dist[k]
			if ok && (v < mindist || mindist == -1) {
				mindist = v
				u = k
			}
		}

		i := slices.Index(Q, u)
		if i == -1 {
			fmt.Println(Q, u)
		}
		if i+1 >= len(Q) {
			Q = Q[:i]
		} else {
			Q = append(Q[:i], Q[i+1:]...)
		}

		neighbours := getNeighbours(u, Q)
		// for each neighbor v of u still in Q
		for _, v := range neighbours {
			if alt := dist[u] + graph[v]; alt < dist[v] {
				dist[v] = alt
				prev[v] = u
			}
		}
	}

	return dist, prev
}

func getNeighbours(u image.Point, Q []image.Point) []image.Point {
	neighbours := []image.Point{
		u.Add(LEFT),
		u.Add(RIGHT),
		u.Add(DOWN),
		u.Add(UP),
	}
	neighbours = slices.DeleteFunc(neighbours, func(n image.Point) bool {
		return slices.Contains(Q, n) && !n.In(BOUNDS)
	})
	return neighbours
}

type Graph struct {
	graph        map[image.Point]int
	starts, ends []image.Point
	bounds       image.Rectangle
}

// Solution for Part 1 of the challenge
func Part1(input []Graph) int {
	rtn := 1
	for _, g := range input {
		tmp := 0
		for i := range g.starts {
			BOUNDS = g.bounds
			d, _ := Dijkstra(g.graph, g.starts[i], g.ends[i])
			tmp += d[g.ends[i]]
		}
		rtn = rtn * tmp
	}
	return rtn
}

type state struct {
	pos []image.Point
	g   int
	h   int
}

func maxhattan(pos, target []image.Point) int {
	rtn := 0
	for i, x := range target {
		t := pos[i].Sub(x)
		t_manhat := int(math.Abs(float64(t.X)) + math.Abs(float64(t.Y)))
		if t_manhat > rtn {
			rtn = t_manhat
		}
	}
	return rtn
}

type stateHeap []state

func (h stateHeap) Len() int { return len(h) }
func (h stateHeap) Less(i, j int) bool {
	return h[i].g+h[i].h < h[j].g+h[j].h
}
func (h stateHeap) Swap(i, j int) { h[i], h[j] = h[j], h[i] }

func (h *stateHeap) Push(x any) {
	*h = append(*h, x.(state))
}

func (h *stateHeap) Pop() any {
	old := *h
	n := len(old)
	x := old[n-1]
	*h = old[0 : n-1]
	return x
}

// not really bfs, more like a hacky A*
func BFS(graph map[image.Point]int, source []image.Point, target []image.Point) int {
	init := state{source, 0, maxhattan(source, target)}
	Q := &stateHeap{init}
	heap.Init(Q)
	explored := make(map[string]int)
	explored[fmt.Sprint(init.pos)] = 0

	for Q.Len() > 0 {
		// Pop off the top of the queue (closest) and get it's index for explored/distance/route
		v := heap.Pop(Q).(state)

		// If our point is at the target, we are done
		if slices.Equal(v.pos, target) {
			return v.g
		}

		for _, d := range []image.Point{LEFT, RIGHT, UP, DOWN} {
			new := slices.Clone(v.pos)
			for i := range new {
				x := new[i].Add(d)
				if _, ok := graph[x]; ok {
					new[i] = x
				}
			}
			new_state := state{new, v.g + 1, maxhattan(new, target)}

			// Check we've not already visited
			if s, ok := explored[fmt.Sprint(new_state.pos)]; !ok || new_state.g < s {
				explored[fmt.Sprint(new_state.pos)] = new_state.g
				heap.Push(Q, new_state)
			}
		}
	}

	return -1
}

// Solution for Part 2 of the challenge
func Part2(input []Graph) int {
	rtn := 1
	for _, g := range input {
		tmp := BFS(g.graph, g.starts, g.ends)
		fmt.Println(tmp)
		rtn = rtn * tmp
	}

	return rtn
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]Graph, error) {
	graphs := strings.Split(input, "\n\n")
	rtn := make([]Graph, 0, len(graphs))
	for _, graph := range graphs {
		traversible := make(map[image.Point]int)
		starts := make([]image.Point, 0)
		ends := make([]image.Point, 0)

		i := 0
		j := 0
		for _, l := range graph {
			if l == 'l' {
				continue
			}
			if l == '\n' {
				i = 0
				j++
				continue
			}
			if l != '#' {
				traversible[image.Pt(i, j)]++
			}
			if l == '@' {
				starts = append(starts, image.Pt(i, j))
			}
			if l == 'S' {
				ends = append(ends, image.Pt(i, j))
			}
			i++
		}

		bounds := image.Rect(0, 0, i, j)

		rtn = append(rtn, Graph{traversible, starts, ends, bounds})
	}

	return rtn, nil
}
