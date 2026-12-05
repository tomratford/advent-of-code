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

	fmt.Println(Part1(p))
	fmt.Println(Part2(p))
}

// Structs and types

func Octal(x int) int {
	oct := fmt.Sprintf("%o", x)
	rtn, err := strconv.Atoi(oct)
	if err != nil {
		panic(err)
	} else {
		return rtn
	}
}

func ParseAndExecute(s string) int {
	ops := strings.Split(s, "][")
	ops[0] = ops[0][1:]
	tmp := ops[len(ops)-1]
	ops[len(ops)-1] = tmp[0 : len(tmp)-1]

	rtn := 0
	for _, o := range ops {
		if o == "bksp" {
			rtn = rtn / 10
		} else if o == "oct" {
			rtn = Octal(rtn)
		} else if o[0] == '*' {
			x, err := strconv.Atoi(o[1:])
			if err == nil {
				rtn = rtn * x
			} else {
				panic(err)
			}
		} else if o[0] == '/' {
			x, err := strconv.Atoi(o[1:])
			if err == nil {
				rtn = rtn / x
			} else {
				panic(err)
			}
		} else if len(o) > 1 && o[1] == '-' {
			tmp := strconv.Itoa(rtn)
			s := strings.ReplaceAll(tmp, string(o[0]), string(o[3]))
			x, err := strconv.Atoi(s)
			if err == nil {
				rtn = x
			} else {
				panic(err)
			}
		} else {
			x, err := strconv.Atoi(o)
			if err == nil {
				rtn = rtn*10 + x
			} else {
				panic(err)
			}
		}
	}

	return rtn
}

// Solution for Part 1 of the challenge
func Part1(input []string) int {
	numbers := make(map[int]int)

	for _, r1 := range input {
		numbers[ParseAndExecute(r1)]++
	}
	for _, r1 := range input {
		for _, r2 := range input {
			numbers[ParseAndExecute(strings.Join([]string{r1, r2}, ""))]++
		}
	}
	for _, r1 := range input {
		for _, r2 := range input {
			for _, r3 := range input {
				numbers[ParseAndExecute(strings.Join([]string{r1, r2, r3}, ""))]++
			}
		}
	}

	rtn := 0
	for k := range numbers {
		rtn += k
	}
	return rtn
}

// Solution for Part 2 of the challenge
func Part2(input []string) int {
	// dynamic programming baybee
	numbers := make(map[string]int)
	rtn := make(map[int]int)
	for _, o := range input {
		tmp := ParseAndExecute(o)
		if tmp != 0 {
			numbers[o] = tmp
			rtn[tmp]++
		}
	}
	for {
		new := make(map[string]int)
		for k, v := range numbers {
			s := "[" + strconv.Itoa(v) + "]"
			for _, o := range input {
				tmp := ParseAndExecute(strings.Join([]string{s, o}, ""))
				if _, ok := rtn[tmp]; tmp != 0 && tmp <= 9999 && !ok {
					new[strings.Join([]string{k, o}, "")] = tmp
					rtn[tmp]++
				}
			}
		}
		numbers = new
		if len(new) == 0 {
			break
		}
	}

	x := 0
	for k := range rtn {
		x += k
	}
	return x
}

// Function to parse the input string (with newlines) into output of choice
func Parse(input string) ([]string, error) {
	words := strings.Split(input, " ")
	return words, nil
}
