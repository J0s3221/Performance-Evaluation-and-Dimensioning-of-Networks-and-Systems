# ======================================================================
# DDRS - Lab 3 - Exercise 3: shortest path from node 1 to node 4
# ======================================================================
# WHAT IT DOES
#   Finds the shortest path from node 1 to node 4 in the network of
#   Figure 1 (costs c12 = c23 = c34 = 1, c13 = c24 = 5) with the node-link
#   (flow conservation) formulation, solved with lpSolve as an LP and,
#   to confirm, with binary variables; checks it by listing all paths.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts given by the professor
#   module 3/images/          <- figures produced by the scripts
#                                (created automatically if it does not exist)
#
# HOW TO RUN
#   Requirement: R with the package lpSolve  (install.packages("lpSolve"))
#   In a terminal, inside the scripts folder:   Rscript E3_ShortestPath.R
#   Running time: about 1 second.
#
# OUTPUT
#   Console: LP and binary solutions, path length, cost of every path 1->4
#   Figure:  ../images/E3_shortest_path.jpeg  link costs and shortest path
#
# EXPECTED RESULTS (report, Exercise 3)
#   x12 = x23 = x34 = 1, x13 = x24 = 0: path 1-2-3-4 with length 3
#   (paths 1-2-4 and 1-3-4 have length 6)
# ======================================================================
library(lpSolve)
dir.create("../images", showWarnings = FALSE)  # folder for the figures

# ---------------------------------------------------------------- data
# Link costs: c12 = c23 = c34 = 1, c13 = c24 = 5
links <- c("1-2", "1-3", "2-3", "2-4", "3-4")
cost  <- c(1, 5, 1, 5, 1)

# Decision variables: x_ij = 1 if link (i,j) is on the path, 0 otherwise
vars <- c("x12", "x13", "x23", "x24", "x34")

# Objective: min c12 x12 + c13 x13 + c23 x23 + c24 x24 + c34 x34
obj <- cost

# Flow conservation at each node: (flow out) - (flow in) = 1 at the origin,
# -1 at the destination and 0 at the other nodes.
#            x12  x13  x23  x24  x34
A <- rbind(c(  1,   1,   0,   0,   0),   # node 1 (origin):       x12 + x13       =  1
           c( -1,   0,   1,   1,   0),   # node 2: x23 + x24 - x12                =  0
           c(  0,  -1,  -1,   0,   1),   # node 3: x34 - x13 - x23                =  0
           c(  0,   0,   0,  -1,  -1))   # node 4 (destination): -x24 - x34       = -1
cd <- c("=", "=", "=", "=")
B  <- c(  1,   0,   0,  -1)
colnames(A) <- vars

# ------------------------------------------------------------ solve
# LP: x_ij >= 0 continuous (lpSolve default). The constraint matrix is a
# node-link incidence matrix (totally unimodular), so the optimal vertex
# is integer and x_ij in {0,1} does not need to be imposed.
solLP  <- lp("min", obj, A, cd, B)
# Same problem with binary variables, to confirm that the LP is enough
solBin <- lp("min", obj, A, cd, B, binary.vec = 1:5)

cat("lpSolve status (0 = optimal): LP", solLP$status, "| binary", solBin$status, "\n")
cat("\nLP solution:\n");     print(setNames(solLP$solution, vars))
cat("Binary solution:\n");   print(setNames(solBin$solution, vars))
cat(sprintf("\nShortest path length: LP = %g, binary = %g\n", solLP$objval, solBin$objval))
cat("Links on the shortest path:", links[solLP$solution > 0.5], "\n")

# Check by enumeration of the three paths from node 1 to node 4
paths <- list("1-2-4" = c(1, 4), "1-3-4" = c(2, 5), "1-2-3-4" = c(1, 3, 5))
cat("\nAll paths 1 -> 4:\n")
for (p in names(paths)) cat(sprintf("  %-8s cost = %g\n", p, sum(cost[paths[[p]]])))

# ------------------------------------------------------------ figure
pos  <- rbind(c(0, 0), c(1, 0.65), c(1, -0.65), c(2, 0))   # node positions
ends <- rbind(c(1, 2), c(1, 3), c(2, 3), c(2, 4), c(3, 4))   # links (from, to)
rad  <- 0.11
onPath <- solLP$solution > 0.5
# name of the path found (the enumerated path that uses exactly these links)
bestPath <- names(paths)[sapply(paths, function(p) setequal(p, which(onPath)))]

jpeg("../images/E3_shortest_path.jpeg", width = 1200, height = 850, res = 200)
par(mar = c(0, 0, 2, 0))
plot(NA, xlim = c(-0.25, 2.25), ylim = c(-0.9, 0.9), asp = 1, axes = FALSE,
     xlab = "", ylab = "",
     main = sprintf("Shortest path %s, length %g", bestPath, solLP$objval))
for (k in 1:5) {
  p <- pos[ends[k, 1], ]; q <- pos[ends[k, 2], ]
  u <- (q - p) / sqrt(sum((q - p)^2))
  arrows(p[1] + rad*u[1], p[2] + rad*u[2], q[1] - rad*u[1], q[2] - rad*u[2],
         length = 0.12, lwd = if (onPath[k]) 3 else 1.5,
         col = if (onPath[k]) "#d62728" else "grey50")
  m <- (p + q) / 2; nrm <- c(-u[2], u[1])
  off <- if (k == 3) c(0.2, 0) else 0.13 * nrm * ifelse(k %in% c(2, 5), -1, 1)
  text(m[1] + off[1], m[2] + off[2], bquote(c[.(sub("-", "", links[k]))] == .(cost[k])),
       cex = 1.1)
}
symbols(pos[, 1], pos[, 2], circles = rep(rad, 4), inches = FALSE, add = TRUE,
        bg = "white", lwd = 1.5)
text(pos[, 1], pos[, 2], 1:4, font = 2)
dev.off()