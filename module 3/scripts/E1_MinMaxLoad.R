# ======================================================================
# DDRS - Lab 3 - Exercise 1: minimization of the maximum link load
# ======================================================================
# WHAT IT DOES
#   Finds the routing of the 4 flows of Figure 1 that minimizes the maximum
#   link load r, with the link-path formulation of the course ("Solution 4"
#   of the teleprob slides), solved with lpSolve:
#     (a) bifurcated routing      -> LP  (path proportions x in [0,1])
#     (b) non-bifurcated routing  -> ILP (path proportions x in {0,1})
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts given by the professor
#   module 3/images/          <- figures produced by the scripts
#                                (created automatically if it does not exist)
#
# HOW TO RUN
#   Requirement: R with the package lpSolve  (install.packages("lpSolve"))
#   In a terminal, inside the scripts folder:   Rscript E1_MinMaxLoad.R
#   (in RStudio: set the working directory to the scripts folder and Source)
#   Running time: about 1 second.
#
# OUTPUT
#   Console: optimal r, value of each variable and traffic/load of each link
#   Figures: ../images/E1_network.jpeg     network of Figure 1
#            ../images/E1_routing.jpeg     traffic and load of each link
#            ../images/E1_link_loads.jpeg  link loads of (a) and (b)
#
# EXPECTED RESULTS (report, Exercise 1)
#   (a) r = 0.45: flow 1 split 1/3 on 1-2-4 and 2/3 on 1-3-4
#   (b) r = 0.60: flow 1 on 1-3-4, all other flows on their direct link
# ======================================================================
library(lpSolve)
dir.create("../images", showWarnings = FALSE)  # folder for the figures

# ---------------------------------------------------------------- data
# Flows (Mb/s): b1: 1->4, b2: 2->4, b3: 2->3, b4: 1->3
b <- c(4.5, 2.5, 4.5, 1.5)
C <- 10                                   # capacity of every link (Mb/s)

# Decision variables (columns of A):
#   x124, x134, x1234 : proportion of flow 1 on paths 1-2-4, 1-3-4, 1-2-3-4
#   x24,  x234        : proportion of flow 2 on paths 2-4, 2-3-4
#   x23               : proportion of flow 3 on path 2-3 (its only path)
#   x13,  x123        : proportion of flow 4 on paths 1-3, 1-2-3
#   r                 : maximum link load
vars <- c("x124","x134","x1234","x24","x234","x23","x13","x123","r")

# Objective: min r
obj <- c(0, 0, 0, 0, 0, 0, 0, 0, 1)

# Constraints  A %*% x  (cd)  B
#             x124  x134 x1234   x24  x234   x23   x13  x123    r
A <- rbind(c(    1,    1,    1,    0,    0,    0,    0,    0,    0),  # flow 1: x124+x134+x1234 = 1
           c(    0,    0,    0,    1,    1,    0,    0,    0,    0),  # flow 2: x24+x234 = 1
           c(    0,    0,    0,    0,    0,    1,    0,    0,    0),  # flow 3: x23 = 1
           c(    0,    0,    0,    0,    0,    0,    1,    1,    0),  # flow 4: x13+x123 = 1
           c( b[1],    0, b[1],    0,    0,    0,    0, b[4],   -C),  # link 1-2: b1(x124+x1234)+b4 x123 <= r C
           c(    0, b[1],    0,    0,    0,    0, b[4],    0,   -C),  # link 1-3: b1 x134 + b4 x13 <= r C
           c(    0,    0, b[1],    0, b[2], b[3],    0, b[4],   -C),  # link 2-3: b1 x1234+b2 x234+b3 x23+b4 x123 <= r C
           c( b[1],    0,    0, b[2],    0,    0,    0,    0,   -C),  # link 2-4: b1 x124 + b2 x24 <= r C
           c(    0, b[1], b[1],    0, b[2],    0,    0,    0,   -C),  # link 3-4: b1(x134+x1234)+b2 x234 <= r C
           c(    0,    0,    0,    0,    0,    0,    0,    0,    1))  # r <= 1
cd <- c("=", "=", "=", "=", "<=", "<=", "<=", "<=", "<=", "<=")
B  <- c(  1,   1,   1,   1,    0,    0,    0,    0,    0,    1)
colnames(A) <- vars

# Rows 5-9 of A give the traffic of each link (without the -C r term)
links <- c("1-2", "1-3", "2-3", "2-4", "3-4")
linkTraffic <- function(x) as.vector(A[5:9, 1:8] %*% x[1:8])

# ------------------------------------------------------------ solve
# x in [0,1] is implied by x >= 0 (lpSolve default) and the flow
# constraints; for (b) the eight x variables are declared binary.
solveMinMax <- function(bifurcated) {
  bin <- if (bifurcated) NULL else 1:8
  s1  <- lp("min", obj, A, cd, B, binary.vec = bin)

  # Tie-breaking (optional): a min-max problem has many optimal routings
  # and lpSolve returns one of them arbitrarily. Keeping r at its optimal
  # value, we choose the routing that carries the least total traffic
  # (shortest paths). This does not change the optimal r.
  obj2 <- c(colSums(A[5:9, 1:8]), 0)      # total traffic carried by the links
  s2   <- lp("min", obj2, rbind(A, c(rep(0, 8), 1)), c(cd, "<="),
             c(B, s1$objval + 1e-9), binary.vec = bin)
  list(r = s1$objval, x = s2$solution, status = c(s1$status, s2$status))
}

printSolution <- function(sol, title) {
  cat("\n=====", title, "=====\n")
  cat("lpSolve status (0 = optimal):", sol$status, "\n")
  cat(sprintf("Minimum maximum link load: r = %.2f\n\n", sol$r))
  print(round(setNames(sol$x, vars), 4))
  y <- linkTraffic(sol$x)
  cat("\nLink traffic and load:\n")
  print(data.frame(link = links, traffic_Mbps = y, load = y / C), row.names = FALSE)
}

solA <- solveMinMax(bifurcated = TRUE)
solB <- solveMinMax(bifurcated = FALSE)
printSolution(solA, "(a) Bifurcated routing")
printSolution(solB, "(b) Non-bifurcated routing")

# ------------------------------------------------------------ figures
# Node coordinates of Figure 1 and links as (from, to)
pos   <- rbind(c(0, 0), c(1, 0.65), c(1, -0.65), c(2, 0))
ends  <- rbind(c(1, 2), c(1, 3), c(2, 3), c(2, 4), c(3, 4))
rad   <- 0.11                             # node radius

drawNetwork <- function(labels = NULL, hot = rep(FALSE, 5), main = "") {
  plot(NA, xlim = c(-0.25, 2.25), ylim = c(-0.9, 0.9), asp = 1,
       axes = FALSE, xlab = "", ylab = "", main = main)
  for (k in 1:5) {
    p <- pos[ends[k, 1], ]; q <- pos[ends[k, 2], ]
    u <- (q - p) / sqrt(sum((q - p)^2))   # unit vector: shorten to the circles
    arrows(p[1] + rad*u[1], p[2] + rad*u[2], q[1] - rad*u[1], q[2] - rad*u[2],
           length = 0.12, lwd = if (hot[k]) 3 else 1.5,
           col = if (hot[k]) "#d62728" else "grey25")
    if (!is.null(labels)) {               # label beside the middle of the link
      m <- (p + q) / 2; nrm <- c(-u[2], u[1])
      off <- if (k == 3) c(if (is.expression(labels)) 0.1 else 0.27, 0) else 0.13 * nrm * ifelse(k %in% c(2, 5), -1, 1)
      text(m[1] + off[1], m[2] + off[2], labels[k], cex = if (is.expression(labels)) 1.4 else 0.9)
    }
  }
  symbols(pos[, 1], pos[, 2], circles = rep(rad, 4), inches = FALSE,
          add = TRUE, bg = "white", lwd = 1.5)
  text(pos[, 1], pos[, 2], 1:4, font = 2)
}

# Figure 1: topology with the link names
jpeg("../images/E1_network.jpeg", width = 1200, height = 800, res = 200)
par(mar = c(0, 0, 0, 0))
drawNetwork(labels = expression(italic(l)[12], italic(l)[13], italic(l)[23],
                                 italic(l)[24], italic(l)[34]))
dev.off()

# Routing solutions: traffic and load of each link; bottleneck links in red
jpeg("../images/E1_routing.jpeg", width = 2000, height = 800, res = 200)
par(mfrow = c(1, 2), mar = c(0, 0, 2, 0))
for (s in list(list(solA, "(a) Bifurcated"), list(solB, "(b) Non-bifurcated"))) {
  y <- linkTraffic(s[[1]]$x)
  drawNetwork(labels = sprintf("%.1f Mb/s\n(%.0f%%)", y, 100 * y / C),
              hot = abs(y / C - s[[1]]$r) < 1e-6,
              main = sprintf("%s: r = %.0f%%", s[[2]], 100 * s[[1]]$r))
}
dev.off()

# Bar chart of the link loads of the two solutions
jpeg("../images/E1_link_loads.jpeg", width = 1600, height = 1000, res = 200)
par(mar = c(4.5, 4.5, 1, 1), las = 1)
L  <- rbind(linkTraffic(solA$x), linkTraffic(solB$x)) / C * 100
bp <- barplot(L, beside = TRUE, names.arg = links, col = c("#257de0", "#f47230"),
              border = NA, ylim = c(0, 100), ylab = "Link load (%)", xlab = "Link",
              space = c(0.1, 0.8))
abline(h = 100 * c(solA$r, solB$r), lty = 2, col = c("#257de0", "#f47230"))
text(bp, L + 3, sprintf("%.0f", L), cex = 0.8)
legend("topright", bty = "n", fill = c("#257de0", "#f47230"), border = NA,
       legend = c(sprintf("(a) Bifurcated, r = %.0f%%", 100 * solA$r),
                  sprintf("(b) Non-bifurcated, r = %.0f%%", 100 * solB$r)))
dev.off()