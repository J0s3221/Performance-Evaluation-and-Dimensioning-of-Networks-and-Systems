# ======================================================================
# DDRS - Lab 3 - Exercise 4b: evolution of the best solution with the
# number of cycles in 5 independent MSLS runs (seeds 1 to 5).
# First run:  for s in 1 2 3 4 5; do Rscript E4b_MSLS.R $s; done
# ======================================================================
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