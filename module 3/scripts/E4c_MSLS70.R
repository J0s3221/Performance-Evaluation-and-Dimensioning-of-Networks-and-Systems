# ======================================================================
# DDRS - Lab 3 - Exercise 4c: maximum link load below 70%
# ======================================================================
# WHAT IT DOES
#   Uses the MSLS of Exercise 4b (lsroute_B.R) to find a routing where all
#   link loads are below 70%, adding the least capacity it can, and then
#   minimizes the average packet delay. Two steps:
#   Step 1 - With all links at 1 Gb/s, the MSLS compares solutions first by
#            the traffic above 70% of the capacity ("excess", in Mb/s) and
#            then by the average delay. In its best routing, the links that
#            are still at or above 70% get the smallest capacity (in Mb/s)
#            that puts their load strictly below 70%.
#   Step 2 - With the new capacities, the MSLS is run again (the first cycle
#            starts from the routing of step 1, which is now feasible) to
#            minimize the average delay with all loads below 70%.
#   Changes to the MSLS of 4b: Evaluate70() replaces Evaluate() (it also
#   returns the excess), and BuildNeighbour() receives 70% of the link
#   capacities, so a rerouted flow sees the links above 70% as full.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file, GreedyRandomized.R)
#   module 3/scripts_helper/  <- course scripts (lsroute_aux.R,
#                                shortestpath.R, BuildNeighbour.R)
#   module 3/images/          <- figures (created if it does not exist)
#
# HOW TO RUN
#   In a terminal, inside the scripts folder:   Rscript E4c_MSLS70.R
#   It needs E4b_results_seed1.RData (written by "Rscript E4b_MSLS.R") for
#   the comparison with solution B of Exercise 4b.
#   Running time: about 3 minutes.
#
# OUTPUT
#   Console: progress of each cycle, links that need more capacity, and the
#            final solution (delay, maximum load, added capacity)
#   File:    E4c_results.RData
#   Figure:  ../images/E4c_loads.jpeg  link loads before and after
# ======================================================================
helperDir="../scripts_helper"
auxFile=list.files(helperDir,pattern="^lsroute_aux\\.R$",recursive=TRUE,full.names=TRUE)
if (length(auxFile)==0) stop("lsroute_aux.R not found in ",normalizePath(helperDir,mustWork=FALSE))
courseDir=dirname(auxFile[1])
source(file.path(courseDir,"lsroute_aux.R"))
source(file.path(courseDir,"shortestpath.R"))
source(file.path(courseDir,"BuildNeighbour.R"))
source("GreedyRandomized.R")
dir.create("../images",showWarnings=FALSE)

set.seed(1)
MaxLoad=0.7          #Maximum allowed link load
numIterations1=10    #MSLS cycles in step 1
numIterations2=10    #MSLS cycles in step 2
numNodes=nrow(R); numRoutes=numNodes^2-numNodes

#Rates matrix (packets/s) of a routing solution
LinkRates=function(Routes) {
  Rates=matrix(0,numNodes,numNodes)
  for (r in Routes) {
    ODRate=Tr[r[1],r[length(r)]]*1e6/8e3
    for (k in 1:(length(r)-1)) Rates[r[k],r[k+1]]=Rates[r[k],r[k+1]]+ODRate
  }
  Rates
}

#Same as the course Evaluate() (average delay and maximum load), plus the
#excess: total traffic above MaxLoad*capacity, in Mb/s. A link with load
#exactly equal to 70% also counts (the load must be strictly below 70%).
#Returns Inf if a route uses a link that does not exist (this can happen
#when BuildNeighbour finds no path with finite cost).
Evaluate70=function(Routes,Mu) {
  for (r in Routes) if (any(R[cbind(r[-length(r)],r[-1])]==0)) return(c(Inf,Inf,Inf))
  Rates=LinkRates(Routes)
  TotalRate=sum(Tr)*1e6/8e3
  LinkDelays=R*(1/(Mu-Rates)+L*1e3/3e8)
  AverageDelay=sum(Rates*LinkDelays)/TotalRate
  Loads=(Rates/Mu)[R==1]
  Excess=sum(pmax(Rates-MaxLoad*Mu+1e-3,0)[R==1])*8e3/1e6  #+1e-3: a load of exactly 70% also counts
  if (max(Loads)>=1) AverageDelay=Inf  #Kleinrock formula not valid
  c(AverageDelay,max(Loads),Excess)
}

#Solution a is better than b: less excess, or same excess and less delay
Better=function(a,b) a[3]<b[3]-1e-9 || (abs(a[3]-b[3])<1e-9 && a[1]<b[1])

#MSLS of lsroute_B.R with the changes described above. Start (optional) is
#the initial solution of the first cycle.
MSLS70=function(Mu,numIterations,Start=NULL) {
  GlobalBest=c(Inf,Inf,Inf)
  for (iter in 1:numIterations) {
    if (iter==1 && !is.null(Start)) CurrentSolution=Start
    else CurrentSolution=GreedyRandomized(R,Tr,L,Mu)
    CurrentObjective=Evaluate70(CurrentSolution,Mu)
    rep=TRUE
    while (rep==TRUE) {
      NeighbourBest=c(Inf,Inf,Inf)
      for (i in 1:numRoutes) {
        NeighbourSolution=BuildNeighbour(CurrentSolution,i,R,Tr,L,MaxLoad*Mu)
        NeighbourObjective=Evaluate70(NeighbourSolution,Mu)
        if (Better(NeighbourObjective,NeighbourBest)) {
          NeighbourBest=NeighbourObjective
          NeighbourBestSolution=NeighbourSolution
        }
      }
      if (Better(NeighbourBest,CurrentObjective)) {
        CurrentObjective=NeighbourBest
        CurrentSolution=NeighbourBestSolution
      } else {
        rep=FALSE
      }
    }
    if (Better(CurrentObjective,GlobalBest)) {
      GlobalBest=CurrentObjective
      GlobalBestSolution=CurrentSolution
    }
    cat(sprintf("  Cycle %d: excess %.1f Mb/s, delay %.4f ms, max load %.3f | best: excess %.1f Mb/s, delay %.4f ms\n",
                iter,CurrentObjective[3],1e3*CurrentObjective[1],CurrentObjective[2],
                GlobalBest[3],1e3*GlobalBest[1]))
  }
  list(Solution=GlobalBestSolution,Objective=GlobalBest)
}

#Prints the links with load >= 70%
PrintLoadedLinks=function(Rates,Mu) {
  w=which(R==1 & Rates>=MaxLoad*Mu,arr.ind=TRUE)
  w=w[order(-Rates[w]),,drop=FALSE]
  for (k in seq_len(nrow(w)))
    cat(sprintf("    link %2d->%2d: %4.0f Mb/s on %4.0f Mb/s (load %.1f%%)\n",w[k,1],w[k,2],
                Rates[w[k,,drop=FALSE]]*8e3/1e6,Mu[w[k,,drop=FALSE]]*8e3/1e6,
                100*Rates[w[k,,drop=FALSE]]/Mu[w[k,,drop=FALSE]]))
}

# ------------------------------------------------- reference: 4b solution
Mu1=matrix(1e9/8e3,numNodes,numNodes)  #All links at 1 Gb/s (packets/s)
load("E4b_results_seed1.RData")        #Solution B of Exercise 4b
SolB=GlobalBestSolution; EvalB=Evaluate70(SolB,Mu1); RatesB=LinkRates(SolB)
cat(sprintf("Solution B (4b): delay %.4f ms, max load %.3f, %d links at or above 70%%\n",
            1e3*EvalB[1],EvalB[2],sum(R==1 & RatesB>=MaxLoad*Mu1)))
PrintLoadedLinks(RatesB,Mu1)
CapB=pmax(1000,floor(RatesB*8e3/1e6/MaxLoad)+1)*(R==1 & RatesB>=MaxLoad*Mu1)
cat(sprintf("Capacity to add keeping the routes of solution B: %.0f Mb/s\n\n",
            sum(pmax(CapB-1000,0))))

# --------------------------------------------------------------- step 1
cat("STEP 1: MSLS with all links at 1 Gb/s (minimize excess, then delay)\n")
StartTime=Sys.time()
Step1=MSLS70(Mu1,numIterations1)
Rates1=LinkRates(Step1$Solution)
cat(sprintf("Best routing: excess %.1f Mb/s, delay %.4f ms, max load %.3f\n",
            Step1$Objective[3],1e3*Step1$Objective[1],Step1$Objective[2]))
cat("  Links at or above 70% (Rates matrix of the best routing):\n")
PrintLoadedLinks(Rates1,Mu1)

#New capacities: smallest integer number of Mb/s with load strictly below 70%
Cap=matrix(1000,numNodes,numNodes)                        #Mb/s
Need=R==1 & Rates1>=MaxLoad*Mu1
Cap[Need]=floor(Rates1[Need]*8e3/1e6/MaxLoad)+1
Mu2=Cap*1e6/8e3
Added=which(Cap>1000 & R==1,arr.ind=TRUE)
cat("  New capacities:\n")
for (k in seq_len(nrow(Added)))
  cat(sprintf("    link %2d->%2d: 1000 -> %d Mb/s (+%d)\n",Added[k,1],Added[k,2],
              Cap[Added[k,,drop=FALSE]],Cap[Added[k,,drop=FALSE]]-1000))
cat(sprintf("  Total capacity added: %d Mb/s on %d links\n\n",sum(Cap[R==1]-1000),nrow(Added)))

# --------------------------------------------------------------- step 2
cat("STEP 2: MSLS with the new capacities (minimize delay, loads < 70%)\n")
Step2=MSLS70(Mu2,numIterations2,Start=Step1$Solution)
Rates2=LinkRates(Step2$Solution)
cat(sprintf("Running time: %.1f minutes\n",as.numeric(difftime(Sys.time(),StartTime,units="mins"))))

# --------------------------------------------------------------- summary
cat("\nFINAL SOLUTION\n")
cat(sprintf("  Average packet delay: %.4f ms (solution B of 4b: %.4f ms)\n",
            1e3*Step2$Objective[1],1e3*EvalB[1]))
cat(sprintf("  Maximum link load:    %.4f (solution B of 4b: %.3f)\n",Step2$Objective[2],EvalB[2]))
cat(sprintf("  Excess above 70%%:     %.3f Mb/s\n",Step2$Objective[3]))
cat(sprintf("  Capacity added:       %d Mb/s (%.2f%% of the %d Mb/s of the network)\n",
            sum(Cap[R==1]-1000),100*sum(Cap[R==1]-1000)/(1000*sum(R)),1000*sum(R)))
cat("  Most loaded links:\n")
w=order(-(Rates2/Mu2)[R==1])[1:5]; lk=which(R==1,arr.ind=TRUE)[w,]
for (k in 1:5) cat(sprintf("    link %2d->%2d: %.2f%%\n",lk[k,1],lk[k,2],100*(Rates2/Mu2)[lk[k,,drop=FALSE]]))
Changed=sum(!mapply(identical,lapply(SolB,as.numeric),lapply(Step2$Solution,as.numeric)))
cat(sprintf("  Routes different from solution B: %d of %d\n",Changed,numRoutes))

save(Step1,Step2,Cap,Rates1,Rates2,RatesB,EvalB,file="E4c_results.RData")

#Figure: link loads of solution B (4b) and of the final solution, sorted
jpeg("../images/E4c_loads.jpeg",width=1800,height=1000,res=200)
par(mar=c(4.5,4.5,1,1),las=1)
lB=sort(100*(RatesB/Mu1)[R==1],decreasing=TRUE); l2=sort(100*(Rates2/Mu2)[R==1],decreasing=TRUE)
plot(lB,type="h",lwd=4,col="#f47230",ylim=c(0,100),xlab="Links (sorted by load)",ylab="Link load (%)")
points(seq_along(l2)+0.35,l2,type="h",lwd=4,col="#257de0")
abline(h=100*MaxLoad,lty=2)
legend("topright",bty="n",lwd=c(4,4,1),lty=c(1,1,2),col=c("#f47230","#257de0","black"),
       legend=c(sprintf("Solution B of 4b: max %.1f%%",100*EvalB[2]),
                sprintf("Exercise 4c: max %.2f%%",100*Step2$Objective[2]),"70% limit"))
dev.off()