# ======================================================================
# DDRS - Lab 3 - Exercise 4b: comparison of 5 independent MSLS runs
# ======================================================================
# WHAT IT DOES
#   Reads the results of the MSLS runs with seeds 1 to 5 (files
#   E4b_results_seed1.RData ... E4b_results_seed5.RData, written by
#   E4b_MSLS.R) and shows how the best solution evolves with the number of
#   cycles in each run (Table 7 and Figure 8 of the report).
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts given by the professor
#   module 3/images/          <- figures produced by the scripts
#                                (created automatically if it does not exist)
#
# HOW TO RUN
#   First run E4b_MSLS.R with the five seeds, then this script, all inside
#   the scripts folder:
#     Rscript E4b_MSLS.R; Rscript E4b_MSLS.R 2; Rscript E4b_MSLS.R 3
#     Rscript E4b_MSLS.R 4; Rscript E4b_MSLS.R 5; Rscript E4b_seeds.R
#   Running time: about 1 second (plus about 1.5 minutes per MSLS run).
#
# OUTPUT
#   Console: table with, for each seed, the best delay after 1, 10 and 100
#            cycles, the cycle where it was found, the maximum link load
#            and the number of greedy starts with a link at 99.9% load
#   Figure:  ../images/E4b_seeds.jpeg  best delay so far vs number of cycles
#
# EXPECTED RESULTS (report, Exercise 4b)
#   Best delays (ms): 1.2073, 1.2072, 1.2067, 1.2069, 1.2069
#   Found at cycles:  11, 83, 7, 24, 51
# ======================================================================
dir.create("../images",showWarnings=FALSE) #folder for the figures
missing=sprintf("E4b_results_seed%d.RData",1:5)
missing=missing[!file.exists(missing)]
if (length(missing)>0) stop("Missing results files: ",paste(missing,collapse=", "),
  "\nRun first, in this folder: Rscript E4b_MSLS.R <seed>  (seeds 1 to 5)")
seeds=1:5
cols=c("#d62728","#257de0","#2ca02c","#9467bd","#f47230")
Best=list(); Summary=data.frame()
for (s in seeds) {
  load(sprintf("E4b_results_seed%d.RData",s))
  Best[[s]]=1e3*BestSoFar
  Summary=rbind(Summary,data.frame(seed=s,
    best_ms=1e3*min(LocalOptDelay,na.rm=TRUE),
    found_at_cycle=which.min(LocalOptDelay),
    best_after_1=1e3*BestSoFar[1], best_after_10=1e3*BestSoFar[10],
    max_load=GlobalBestAll[2],
    bad_starts=sum(InitialDelay>1.5e-3)))   #greedy starts with a link at 99.9%
}
print(Summary, digits=5)

jpeg("../images/E4b_seeds.jpeg", width=1800, height=1000, res=200)
par(mar=c(4.5,6,1,1), las=1)
plot(NA, xlim=c(1,length(Best[[1]])), ylim=range(unlist(Best)),
     xlab="Cycle", ylab="")
title(ylab="Best average packet delay so far (ms)", line=4.5)
for (s in seeds) lines(Best[[s]], type="s", lwd=2, col=cols[s])
legend("topright", bty="n", lwd=2, col=cols, legend=paste("Seed", seeds))
dev.off()