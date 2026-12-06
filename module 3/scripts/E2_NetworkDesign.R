# ======================================================================
# DDRS - Lab 3 - Exercise 2: network design (capacities + routing)
# ======================================================================
# WHAT IT DOES
#   Finds the link capacities and routes of minimum cost for the network
#   of Figure 1, with capacity installed in modules of alpha = 2 Mb/s that
#   cost xi = 1000 euros each (link-path formulation of the "Network
#   design" slides), solved with lpSolve:
#     (a) bifurcated routing      -> x in [0,1], y integer   (MILP)
#     (b) non-bifurcated routing  -> x in {0,1}, y integer   (ILP)
#   It also prints the lower bound used in the report (cut argument).
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts given by the professor
#   module 3/images/          <- figures produced by the scripts
#                                (created automatically if it does not exist)
#
# HOW TO RUN
#   Requirement: R with the package lpSolve  (install.packages("lpSolve"))
#   In a terminal, inside the scripts folder:   Rscript E2_NetworkDesign.R
#   Running time: about 1 second.
#
# OUTPUT
#   Console: minimum cost, value of each variable, modules/capacity/traffic
#            of each link, and the lower bound on the number of modules
#   Figure:  ../images/E2_design.jpeg  installed modules and traffic per link
#
# EXPECTED RESULTS (report, Exercise 2)
#   (a) 10 modules = 10000 euros  (modules on 1-2,1-3,2-3,2-4,3-4: 2,1,3,3,1)
#   (b) 10 modules = 10000 euros  (modules: 3,0,3,4,0)
#   Lower bound: 3 + 4 + 3 = 10 modules
# ======================================================================
library(lpSolve)
dir.create("../images", showWarnings = FALSE)  # folder for the figures

# ---------------------------------------------------------------- data
b     <- c(4.5, 2.5, 4.5, 1.5)   # flows (Mb/s): 1->4, 2->4, 2->3, 1->3
alpha <- 2                       # capacity of one module (Mb/s)
xi    <- 1000                    # cost of one module (euros)
a     <- alpha                   # short name used in the matrix A

# Decision variables (columns of A):
#   x124, x134, x1234, x24, x234, x23, x13, x123 : proportion of each flow
#                                                  on each path (as in Ex. 1)
#   y12, y13, y23, y24, y34 : number of modules installed on each link
vars  <- c("x124","x134","x1234","x24","x234","x23","x13","x123",
           "y12","y13","y23","y24","y34")
links <- c("1-2", "1-3", "2-3", "2-4", "3-4")

# Objective: minimize the cost xi*(y12 + y13 + y23 + y24 + y34)
obj <- c(0, 0, 0, 0, 0, 0, 0, 0, xi, xi, xi, xi, xi)

# Constraints  A %*% x  (cd)  B
# (a = alpha: capacity of one module)
#            x124 x134 x1234 x24 x234  x23  x13 x123  y12  y13  y23  y24  y34
A <- rbind(c(   1,   1,   1,   0,   0,   0,   0,   0,   0,   0,   0,   0,   0), # flow 1
           c(   0,   0,   0,   1,   1,   0,   0,   0,   0,   0,   0,   0,   0), # flow 2
           c(   0,   0,   0,   0,   0,   1,   0,   0,   0,   0,   0,   0,   0), # flow 3
           c(   0,   0,   0,   0,   0,   0,   1,   1,   0,   0,   0,   0,   0), # flow 4
           c(b[1],   0,b[1],   0,   0,   0,   0,b[4],  -a,   0,   0,   0,   0), # link 1-2
           c(   0,b[1],   0,   0,   0,   0,b[4],   0,   0,  -a,   0,   0,   0), # link 1-3
           c(   0,   0,b[1],   0,b[2],b[3],   0,b[4],   0,   0,  -a,   0,   0), # link 2-3
           c(b[1],   0,   0,b[2],   0,   0,   0,   0,   0,   0,   0,  -a,   0), # link 2-4
           c(   0,b[1],b[1],   0,b[2],   0,   0,   0,   0,   0,   0,   0,  -a)) # link 3-4
cd <- c("=", "=", "=", "=", "<=", "<=", "<=", "<=", "<=")
B  <- c(  1,   1,   1,   1,    0,    0,    0,    0,    0)
colnames(A) <- vars

linkTraffic <- function(sol) as.vector(A[5:9, 1:8] %*% sol[1:8])

# ------------------------------------------------------------ solve
# y (columns 9-13) are always integer; in (b) x (columns 1-8) are binary.
solveDesign <- function(bifurcated) {
  bin <- if (bifurcated) NULL else 1:8
  s1  <- lp("min", obj, A, cd, B, int.vec = 9:13, binary.vec = bin)

  # Tie-breaking (optional): several designs can have the minimum cost.
  # Keeping the cost at its optimal value, choose the one that carries the
  # least total traffic (shortest paths). It does not change the cost.
  obj2 <- c(colSums(A[5:9, 1:8]), rep(0, 5))
  s2   <- lp("min", obj2, rbind(A, obj), c(cd, "<="), c(B, s1$objval + 1e-6),
             int.vec = 9:13, binary.vec = bin)
  list(cost = s1$objval, sol = s2$solution, status = c(s1$status, s2$status))
}

printDesign <- function(d, title) {
  cat("\n=====", title, "=====\n")
  cat("lpSolve status (0 = optimal):", d$status, "\n")
  cat(sprintf("Minimum cost: %.0f euros (%d modules)\n\n", d$cost, round(d$cost / xi)))
  print(round(setNames(d$sol, vars), 4))
  y <- linkTraffic(d$sol); m <- round(d$sol[9:13])
  cat("\nPer link:\n")
  print(data.frame(link = links, modules = m, capacity_Mbps = alpha * m,
                   traffic_Mbps = y,
                   load = ifelse(m > 0, round(y / (alpha * m), 3), NA)),
        row.names = FALSE)
}

desA <- solveDesign(bifurcated = TRUE)
desB <- solveDesign(bifurcated = FALSE)
printDesign(desA, "(a) Bifurcated routing")
printDesign(desB, "(b) Non-bifurcated routing")

# Lower bound (cut argument used in the report): three disjoint sets of links
# that must carry a known amount of traffic in ANY routing
#   - links leaving node 1 (1-2, 1-3): flows 1 and 4 -> b1 + b4
#   - links entering node 4 (2-4, 3-4): flows 1 and 2 -> b1 + b2
#   - link 2-3: flow 3, which has no other path      -> b3
cutTraffic <- c(b[1] + b[4], b[1] + b[2], b[3])
cat("\nLower bound: modules >=", paste(ceiling(cutTraffic / alpha), collapse = " + "),
    "=", sum(ceiling(cutTraffic / alpha)), "\n")

# ------------------------------------------------------------ figures
pos  <- rbind(c(0, 0), c(1, 0.65), c(1, -0.65), c(2, 0))   # node positions
ends <- rbind(c(1, 2), c(1, 3), c(2, 3), c(2, 4), c(3, 4))   # links (from, to)
rad  <- 0.11

drawNetwork <- function(labels, used, main = "") {
  plot(NA, xlim = c(-0.25, 2.25), ylim = c(-0.9, 0.9), asp = 1,
       axes = FALSE, xlab = "", ylab = "", main = main)
  for (k in 1:5) {
    p <- pos[ends[k, 1], ]; q <- pos[ends[k, 2], ]
    u <- (q - p) / sqrt(sum((q - p)^2))
    arrows(p[1] + rad*u[1], p[2] + rad*u[2], q[1] - rad*u[1], q[2] - rad*u[2],
           length = 0.12, lwd = if (used[k]) 2.5 else 1,
           lty = if (used[k]) 1 else 2, col = if (used[k]) "#257de0" else "grey60")
    m <- (p + q) / 2; nrm <- c(-u[2], u[1])
    off <- if (k == 3) c(0.3, 0) else 0.22 * nrm * ifelse(k %in% c(2, 5), -1, 1)
    text(m[1] + off[1], m[2] + off[2], labels[k], cex = 0.75)
  }
  symbols(pos[, 1], pos[, 2], circles = rep(rad, 4), inches = FALSE,
          add = TRUE, bg = "white", lwd = 1.5)
  text(pos[, 1], pos[, 2], 1:4, font = 2)
}

# Installed modules, capacity and traffic of each link (unused links dashed)
jpeg("../images/E2_design.jpeg", width = 2000, height = 850, res = 200)
par(mfrow = c(1, 2), mar = c(0, 0, 2, 0))
for (d in list(list(desA, "(a) Bifurcated"), list(desB, "(b) Non-bifurcated"))) {
  y <- linkTraffic(d[[1]]$sol); m <- round(d[[1]]$sol[9:13])
  lab <- ifelse(m > 0, sprintf("%d mod. = %d Mb/s\n%.1f Mb/s used", m, alpha * m, y),
                "not installed")
  drawNetwork(lab, used = m > 0,
              main = sprintf("%s: %d modules, %.0f euros", d[[2]],
                             round(d[[1]]$cost / xi), d[[1]]$cost))
}
dev.off()