library(stringr)
library(MASS)

#setwd("2026/day-7")
x <- readLines("input.txt")

words <- unlist(str_match_all(x, "\\b[A-Z]+\\b")) |> unique() |> sort() 

# extract betweens
b <- str_match(x, "^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$")[, 2:4]
b <- b[complete.cases(b),]
bd <- apply(b, 1, \(x) match(x, words))
A1 <- matrix(0, nrow = nrow(b), ncol = length(words))
b1 <- complex(nrow(b))
for (i in seq_len(nrow(b))) {
  A1[i, bd[1,i]] <- 1
  A1[i, bd[2,i]] <- -1/2
  A1[i, bd[3,i]] <- -1/2
}

# extract moves
m <- str_match(x, "^([A-Z]+) is ([+-]?\\d+),([+-]?\\d+) from ([A-Z]+)$")
m <- cbind(name = m[, 2], ref = m[, 5], dx = m[, 3], dy = m[, 4])
m <- m[complete.cases(m),]
A2 <- matrix(0, nrow = nrow(m), ncol = length(words))
b2 <- complex(nrow(m))
for (i in seq_len(nrow(m))) {
  b2[i] <- complex(real = m[i,3], imaginary = m[i,4])
  A2[i, match(m[i,1], words)] <- 1
  A2[i, match(m[i,2], words)] <- -1
}

# extract exacts
e <- str_match(x, "^([A-Z]+) is at (-?\\d+),(-?\\d+)$")[, 2:4, drop = FALSE]
e <- e[complete.cases(e),]
A3 <- matrix(0, nrow = nrow(e), ncol = length(words))
b3 <- complex(nrow(e))
for (i in seq_len(nrow(e))) {
  b3[i] <- complex(real = e[i,2], imaginary = e[i,3])
  A3[i, match(e[i,1], words)] <- 1
}

A <- rbind(A1, A2, A3)
b <- c(b1, b2, b3)

x <- ginv(A) %*% b
x[match("X", words),]
