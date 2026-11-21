# Exercise 14 a) - Exhaustive check of the trial-and-error solution: tries every
# combination of routes and link capacities and keeps the cheapest one with all
# flow blocking probabilities < 1% (reduced load approximation, same algorithm
# as reducload_cost.R).
# Links: 1: 1-2, 2: 2-3, 3: 1-4, 4: 2-4, 5: 4-3
erlB <- function(ro, n) { i <- 0:n; ro^n / factorial(n) / sum(ro^i / factorial(i)) }
costs <- c(500, 500, 100, 1000, 100)
load  <- 0.5
# Loop-free candidate routes of each flow (as link numbers)
routes <- list(f1 = list(c(1), c(3, 4), c(3, 5, 2)),           # 1 -> 2
               f2 = list(c(2), c(4, 5), c(1, 3, 5)),           # 2 -> 3
               f3 = list(c(3, 5), c(1, 2), c(3, 4, 2), c(1, 4, 5)))  # 1 -> 3

reduced_load <- function(cap, rts) {   # returns flow blocking probabilities
  B <- rep(0, 5); prev <- rep(Inf, 5)
  while (max(abs(B - prev)) > 1e-5) {
    prev <- B; L <- rep(0, 5)
    for (r in rts) for (j in r) L[j] <- L[j] + load * prod(1 - B[setdiff(r, j)])
    B <- sapply(1:5, function(m) erlB(L[m], cap[m]))
  }
  sapply(rts, function(r) 1 - prod(1 - B[r]))
}

best <- list(cost = Inf); ncheck <- 0
for (a in routes$f1) for (b in routes$f2) for (c in routes$f3) {
  rts <- list(a, b, c); used <- sort(unique(unlist(rts)))
  grid <- as.matrix(expand.grid(rep(list(3:7), length(used))))   # < 3 circuits can never give < 1%
  for (g in seq_len(nrow(grid))) {
    cap <- rep(0, 5); cap[used] <- grid[g, ]
    cost <- sum(cap * costs)
    if (cost > best$cost) next
    fb <- reduced_load(cap, rts); ncheck <- ncheck + 1
    if (all(fb < 0.01) && cost < best$cost - 1e-9) best <- list(cost = cost, cap = cap, rts = rts, fb = fb)
    else if (all(fb < 0.01) && abs(cost - best$cost) < 1e-9) cat("Tie:", cost, "caps", cap, "routes",
        sapply(rts, paste, collapse = "-"), "\n")
  }
}
cat("Configurations evaluated:", ncheck, "\n")
cat("Minimum cost:", best$cost, "Euros\nCapacities (links 1-5):", best$cap, "\n")
cat("Routes (links):", sapply(best$rts, paste, collapse = "-"), "\n")
cat("Flow blocking:", sprintf("%.5f", best$fb), "\n")