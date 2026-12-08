/*
Advent of code; Year YYYY, Day XX

# Some notes on the challenge or solution here

usage:

	go run main.go path/to/input.txt
*/
package main

import (
	"fmt"
	"math"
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

	fmt.Println(Part2(p))
}

// Structs and types

type Password struct {
	Seed          string
	Start, Length int
}

func Reverse[E any](s []E) []E {
	b := make([]E, 0, len(s))

	for i := len(s) - 1; i >= 0; i-- {
		b = append(b, s[i])
	}
	return b
}

// Solution for Part 1 of the challenge
func Part1(input Password) string {
	var b strings.Builder

	b.WriteString(input.Seed)

	i := 0
	for b.Len() < (input.Start + input.Length + 1) {
		temp := []byte(b.String())
		take := temp[i : (2*i)+1]
		b.Write(Reverse(take))
		i++
	}
	return b.String()[input.Start-1 : input.Start+input.Length-1]
}

func (p *Password) a(n int) int {
	if n < len(p.Seed) {
		return n
	} else {
		n = n - len(p.Seed)
		k := int((math.Sqrt(float64(8*n+1)) - 1) / 2)
		return (k * (k + 5) / 2) - n
	}
}

func (p *Password) At(n int) byte {
	if n < len(p.Seed) {
		return p.Seed[n]
	} else {
		return p.At(p.a(n))
	}
}

// Solution for Part 2 of the challenge
func Part2(input Password) string {
	// OK so, I think it's another case of working backwards
	new_start := 100000000000000 + input.Start - 1
	var b strings.Builder
	for i := 0; i < input.Length; i++ {
		b.WriteByte(input.At(new_start + i))
	}
	return b.String()
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) (Password, error) {
	var seed string
	var start, length int
	_, err := fmt.Sscanf(input, "Seed: %s\nPassword start: %d\nPassword length: %d", &seed, &start, &length)
	if err != nil {
		return Password{}, err
	}
	return Password{
		Seed:   seed,
		Start:  start,
		Length: length,
	}, nil
}
