# ======================================================================
# DDRS - Lab 3 - Exercise 4b: Multi-Start Local Search (MSLS)
# ======================================================================
# WHAT IT DOES
#   This is the course script lsroute_B.R (MSLS of Annex I of the guide);
#   the lines marked #ADDED record the evolution of the search in each
#   cycle, compare the best solution with solution A (shortest km path),
#   save the results and draw the figures. 100 cycles, as in lsroute_B.R.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts given by the professor
#   module 3/images/          <- figures produced by the scripts
#                                (created automatically if it does not exist)
#   Course files used (in scripts_helper or one of its subfolders):
#     lsroute_aux.R, shortestpath.R, BuildNeighbour.R, Evaluate.R
#   Our file used (in the scripts folder): GreedyRandomized.R
#
# HOW TO RUN
#   In a terminal, inside the scripts folder:
#     Rscript E4b_MSLS.R        -> seed 1 (main run: figures of the report)
#     Rscript E4b_MSLS.R 2      -> seed 2 (results file only, no figures)
#   To reproduce all the results of the report (seeds 1 to 5, then the
#   comparison of the five runs):
#     Rscript E4b_MSLS.R; Rscript E4b_MSLS.R 2; Rscript E4b_MSLS.R 3
#     Rscript E4b_MSLS.R 4; Rscript E4b_MSLS.R 5; Rscript E4b_seeds.R
#   Running time: about 1.5 minutes per seed.
#   If the course files are elsewhere, change helperDir below.
#
# OUTPUT
#   Console: average delay and maximum load of each cycle and a summary
#            (best solution, statistics of the cycles, solutions A and B)
#   File:    E4b_results_seed<seed>.RData  (used by E4b_seeds.R)
#   Figures (seed 1 only):
#            ../images/E4b_evolution.jpeg   evolution of the search
#            ../images/E4b_link_loads.jpeg  link loads of solutions A and B
#
# EXPECTED RESULTS (report, Exercise 4b, seed 1)
#   Solution A: average delay 2.0546 ms, max load 0.999, 8 links above 80%
#   Solution B: average delay 1.2073 ms, max load 0.864, 2 links above 80%
#   Best solution found at cycle 11; local optima between 1.2073 and
#   1.2109 ms (24 distinct values); 2 to 9 local search moves per cycle
# ======================================================================
#ADDED: the course files are in a different folder (scripts_helper);
#the script looks for lsroute_aux.R inside it (also in subfolders) and
#sources all the course files from that folder. Run from the scripts folder.
helperDir="../scripts_helper"
auxFile=list.files(helperDir,pattern="^lsroute_aux\\.R$",recursive=TRUE,full.names=TRUE)
if (length(auxFile)==0) stop("lsroute_aux.R not found in ",normalizePath(helperDir,mustWork=FALSE),
                             " - set helperDir to the folder with the course files")
courseDir=dirname(auxFile[1])
cat("Course files from:",normalizePath(courseDir),"\n")
dir.create("../images",showWarnings=FALSE) #folder for the figures

source(file.path(courseDir,"lsroute_aux.R"))
source(file.path(courseDir,"shortestpath.R"))
source("GreedyRandomized.R") #our function (in this folder)
source(file.path(courseDir,"BuildNeighbour.R"))
source(file.path(courseDir,"Evaluate.R"))

#ADDED: seed for reproducible results (optional command-line argument;
#e.g. "Rscript E4b_MSLS.R 2" runs with seed 2; figures only for seed 1)
args=commandArgs(trailingOnly=TRUE)
seed=if (length(args)>0) as.integer(args[1]) else 1
set.seed(seed)
numIterations=100

numNodes=nrow(R) #Total number of nodes
numODPairs=numNodes^2-numNodes #Total number of OD Pairs
numRoutes=numODPairs #Total number of routes

Mu=1e9/8e3 #Service rate in packets/second

#ADDED: vectors that record the evolution of the search (one entry per cycle)
InitialDelay=rep(NA,numIterations) #Average delay of the greedy randomized solution
InitialLoad=rep(NA,numIterations) #Maximum link load of the greedy randomized solution
LocalOptDelay=rep(NA,numIterations) #Average delay of the local optimum
NumMoves=rep(NA,numIterations) #Number of local search moves
BestSoFar=rep(NA,numIterations) #Best average delay found up to this cycle
StartTime=Sys.time()

GlobalBest=Inf
for (iter in 1:numIterations) {
  CurrentSolution=GreedyRandomized(R,Tr,L,Mu)
  CurrentObjective=Evaluate(CurrentSolution,Tr,R,Mu)
  print(CurrentObjective)
  CurrentAvgDelay=CurrentObjective[1]
  InitialDelay[iter]=CurrentObjective[1]; InitialLoad[iter]=CurrentObjective[2] #ADDED
  if (CurrentObjective[2]>1) {
    cat(sprintf("Maximum link load > 1 at start of iteration %d",iter),"\n")
    BestSoFar[iter]=GlobalBest #ADDED
    next
  }
  NumMoves[iter]=0 #ADDED
  rep=TRUE
  while (rep==TRUE) {
    NeighbourBest=Inf
    for (i in 1:numRoutes) { #Iterates over neighbor solutions
      NeighbourSolution=BuildNeighbour(CurrentSolution,i,R,Tr,L,Mu)
      NeighbourObjective=Evaluate(NeighbourSolution,Tr,R,Mu)
      NeighbourAvgDelay=NeighbourObjective[1]
      if (NeighbourObjective[2]>1) {
        cat(sprintf("Maximum link load > 1 at iteration %d and route %d",iter,i),"\n")
        next
      }
      if (NeighbourAvgDelay<NeighbourBest) {
        NeighbourBest=NeighbourAvgDelay
        NeighbourBestSolution=NeighbourSolution
      }
    }
    if (NeighbourBest < CurrentAvgDelay) {
      CurrentAvgDelay=NeighbourBest
      CurrentSolution=NeighbourBestSolution
      NumMoves[iter]=NumMoves[iter]+1 #ADDED
    } else {
      rep=FALSE
    }
  }
  if (CurrentAvgDelay < GlobalBest) {
    GlobalBestSolution=CurrentSolution
    GlobalBest=CurrentAvgDelay
  }
  LocalOptDelay[iter]=CurrentAvgDelay; BestSoFar[iter]=GlobalBest #ADDED
  cat(sprintf("Cycle %d: initial %.4f ms -> local optimum %.4f ms (%d moves); best %.4f ms\n",
              iter,1e3*InitialDelay[iter],1e3*CurrentAvgDelay,NumMoves[iter],1e3*GlobalBest)) #ADDED
}

GlobalBestAll=Evaluate(GlobalBestSolution,Tr,R,Mu)

cat(sprintf("Maximum link load in scenario C = %f",GlobalBestAll[2]),"\n")
cat(sprintf("Average packet delay in scenario C = %f",GlobalBestAll[1]),"\n")

# ======================================================================
#ADDED: summary, comparison with solution A, results file and figures
# ======================================================================
cat(sprintf("Running time: %.1f minutes\n", as.numeric(difftime(Sys.time(),StartTime,units="mins"))))
cat(sprintf("Cycle where the best solution was found: %d\n", which.min(LocalOptDelay)))
cat(sprintf("Greedy randomized solutions: mean %.4f ms, min %.4f ms, max %.4f ms\n",
            1e3*mean(InitialDelay),1e3*min(InitialDelay),1e3*max(InitialDelay)))
cat(sprintf("Local optima: mean %.4f ms, min %.4f ms, max %.4f ms; distinct values: %d\n",
            1e3*mean(LocalOptDelay,na.rm=TRUE),1e3*min(LocalOptDelay,na.rm=TRUE),
            1e3*max(LocalOptDelay,na.rm=TRUE),length(unique(round(LocalOptDelay,9)))))
cat(sprintf("Local search moves per cycle: mean %.1f, min %d, max %d\n",
            mean(NumMoves,na.rm=TRUE),min(NumMoves,na.rm=TRUE),max(NumMoves,na.rm=TRUE)))

#Rates matrix of a solution (packets/s), used for the link loads
RatesOf=function(Routes) {
  Rates=matrix(0,numNodes,numNodes)
  for (r in Routes) for (k in 1:(length(r)-1))
    Rates[r[k],r[k+1]]=Rates[r[k],r[k+1]]+Tr[r[1],r[length(r)]]*1e6/8e3
  Rates
}
#Solution A: shortest kilometric path of each flow (as in lsroute_A.R)
Costs=L;Costs[R==0]=Inf
RoutesA=list()
for (i in 1:numNodes) for (j in 1:numNodes) if (i!=j) {
  rc=ShortestPath(Costs,i,j); RoutesA[[length(RoutesA)+1]]=rc[-length(rc)]
}
EvalA=Evaluate(RoutesA,Tr,R,Mu)
LoadsA=(RatesOf(RoutesA)/Mu)[R==1]
LoadsB=(RatesOf(GlobalBestSolution)/Mu)[R==1]
cat(sprintf("Solution A: average delay %.4f ms, max load %.3f, links above 80%%: %d\n",
            1e3*EvalA[1],EvalA[2],sum(LoadsA>0.8)))
cat(sprintf("Solution B: average delay %.4f ms, max load %.3f, links above 80%%: %d\n",
            1e3*GlobalBestAll[1],GlobalBestAll[2],sum(LoadsB>0.8)))
#Average propagation delay of a packet in each solution
PropDelay=function(Routes) sum(sapply(Routes,function(r)
  Tr[r[1],r[length(r)]]*sum(L[cbind(r[-length(r)],r[-1])])*1e3/3e8))/sum(Tr)
cat(sprintf("Average propagation delay: A %.4f ms, B %.4f ms\n",
            1e3*PropDelay(RoutesA),1e3*PropDelay(GlobalBestSolution)))

save(InitialDelay,InitialLoad,LocalOptDelay,NumMoves,BestSoFar,GlobalBestSolution,
     GlobalBestAll,EvalA,RoutesA,LoadsA,LoadsB,file=sprintf("E4b_results_seed%d.RData",seed))
if (seed==1) { #ADDED: figures only for the main run

#Figure 1: evolution of the search with the number of cycles
#(left: all solutions; right: zoom on the local optima)
jpeg("../images/E4b_evolution.jpeg", width=2200, height=950, res=200)
par(mfrow=c(1,2), mar=c(4.5,6,2,1), las=1)
plot(1:numIterations,1e3*InitialDelay,pch=1,col="grey60",
     ylim=c(1.15,1e3*max(c(InitialDelay,EvalA[1]))),
     xlab="Cycle",ylab="",main="All solutions")
title(ylab="Average packet delay (ms)",line=4.5)
points(1:numIterations,1e3*LocalOptDelay,pch=16,col="#257de0",cex=0.7)
abline(h=1e3*EvalA[1],lty=2)
legend("right",bty="n",cex=0.8,pch=c(1,16,NA),lty=c(NA,NA,2),
       col=c("grey60","#257de0","black"),
       legend=c("Greedy randomized solution","Local optimum","Solution A (shortest km)"))
plot(1:numIterations,1e3*LocalOptDelay,pch=16,col="#257de0",cex=0.7,
     xlab="Cycle",ylab="",main="Zoom: local optima")
title(ylab="Average packet delay (ms)",line=4.5)
lines(1:numIterations,1e3*BestSoFar,type="s",lwd=2.5,col="#d62728")
yr=range(1e3*LocalOptDelay,na.rm=TRUE)
legend(numIterations/2, yr[1]+0.35*diff(yr), yjust=0.5, xjust=0.5,
       bty="n",cex=0.8,pch=c(16,NA),lty=c(NA,1),lwd=c(NA,2.5),
       col=c("#257de0","#d62728"),legend=c("Local optimum","Best solution so far"))
dev.off()

#Figure 2: link loads of solutions A and B (links sorted by load)
jpeg("../images/E4b_link_loads.jpeg", width=1800, height=1000, res=200)
par(mar=c(4.5,4.5,1,1), las=1)
plot(sort(LoadsA,decreasing=TRUE)*100,type="h",lwd=4,col="#f47230",ylim=c(0,100),
     xlab="Links (sorted by load)",ylab="Link load (%)")
points(seq_along(LoadsB)+0.35,sort(LoadsB,decreasing=TRUE)*100,type="h",lwd=4,col="#257de0")
legend("topright",bty="n",lwd=4,col=c("#f47230","#257de0"),
       legend=c(sprintf("Solution A: max %.1f%%",100*EvalA[2]),
                sprintf("Solution B (MSLS): max %.1f%%",100*GlobalBestAll[2])))
dev.off()
} #end of figures