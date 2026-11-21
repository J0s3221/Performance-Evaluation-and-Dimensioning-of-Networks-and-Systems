# Exercise 14 b) - Runs the course simulator cnet.R (files used unchanged) for
# the optimal solution with several seeds, and computes the flow blocking
# probabilities with 95% confidence intervals. The scenario below is what is
# written in the parameters() function of the course parameters.R.
#
# Usage (works from any folder):
#   Rscript E14_sim.R          20 runs -> E14_sim_results.csv + summary
#   Rscript E14_sim.R 3        quick check with 3 runs -> E14_sim_results_quick.csv

CNET_DIR <- "../scripts_helper/cnet"   # folder with cnet.R and its routines

# ---- Simulation scenario (contents of parameters()) -------------------------
# Links: 1: 1-2, 2: 2-3, 3: 1-4, 4: 2-4, 5: 4-3 (capacities in circuits)
LINK_CAPACITIES <- c(5, 0, 5, 0, 5)
FLOWS <- list(list(duration = 1, rate = 0.5, bwd = 1, route = c(1)),        # flow 1: 1-2
              list(duration = 1, rate = 0.5, bwd = 1, route = c(1, 3, 5)),  # flow 2: 2-1-4-3
              list(duration = 1, rate = 0.5, bwd = 1, route = c(3, 5)))     # flow 3: 1-4-3
END_TIME <- 100000 * (1 / 0.5)   # 10x the course default, since blocking is < 1%

# ---- Locate this script's folder and load the simulator routines -----------
file_arg    <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_path <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)  # Rscript encodes spaces as ~+~
script_dir  <- if (length(file_arg)) dirname(normalizePath(script_path)) else getwd()
cnet_dir    <- normalizePath(file.path(script_dir, CNET_DIR), mustWork = TRUE)
for (f in c("init.R", "timing.R", "arrivals.R", "departures.R"))
  source(file.path(cnet_dir, f))

# ---- One run: same main loop as cnet.R ----------------------------------------
run_once <- function(seed) {
  set.seed(seed)
  LinkCapacities <<- LINK_CAPACITIES; Flows <<- FLOWS; endTime <<- END_TIME
  init()
  while (Time < endTime) {
    ev <- timing()
    if (ev[2] == 1) arrivals(ev[3]) else departures(ev[3])
  }
  FlowStats[, 2] / FlowStats[, 1]          # blocking probability of each flow (as report.R)
}

args   <- as.numeric(commandArgs(TRUE))
nruns  <- if (length(args) == 1) args[1] else 20
res <- t(sapply(1:nruns, function(s) { cat("Run", s, "\n"); run_once(s) }))
colnames(res) <- paste0("flow", 1:length(FLOWS))
out_file <- if (nruns == 20) "E14_sim_results.csv" else "E14_sim_results_quick.csv"
write.csv(data.frame(seed = 1:nruns, res), file.path(script_dir, out_file), row.names = FALSE)

# ---- Summary: mean of the runs, 95% Student-t CI, reduced load value --------
rl <- c(0.00303, 0.00903, 0.00602)       # reduced load approximation (E14_run.R, step 4)
cat("\nFlow blocking probability (%): mean of", nruns, "runs +- 95% CI half-width\n")
for (k in 1:ncol(res)) {
  hw <- qt(0.975, nruns - 1) * sd(res[, k]) / sqrt(nruns)
  cat(sprintf("flow %d: simulation %.3f +- %.3f | reduced load %.3f\n",
              k, 100 * mean(res[, k]), 100 * hw, 100 * rl[k]))
}