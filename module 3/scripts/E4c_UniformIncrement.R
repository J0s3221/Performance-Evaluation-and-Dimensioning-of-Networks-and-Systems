# ======================================================================
# DDRS - Lab 3 - Exercise 4c: maximum link load below 70%
#                (uniform capacity increment, method given in class)
# ======================================================================
# WHAT IT DOES
#   Finds a routing with all link loads below 70% with the MSLS of
#   Exercise 4b, following the method explained by the professor:
#   1. All links get the same capacity increment Delta over 1 Gb/s
#      (capacity 1000 + Delta Mb/s).
#   2. The MSLS of 4b (same code as E4b_MSLS.R: GreedyRandomized,
#      BuildNeighbour, Evaluate; minimizes the average delay) gives the
#      best routing and its maximum link load.
#   3. Delta is decreased, equally on all links, down to the smallest value
#      for which the maximum link load is still below 70%.
#   4. In the routing found for that Delta, the links that need the extra
#      capacity keep it, and the others go back to 1000 Mb/s. Since every
#      link carries some traffic, a link "needs" the increment when its
#      traffic is 700 Mb/s or more (at 1000 Mb/s its load would not be
#      below 70%); links below 700 Mb/s go back to 1000 Mb/s.
#   Finally, the MSLS is run again with the final capacities (different per
#   link) to check whether the routing stays the same and whether the
#   maximum link load is still below 70%.
#
#   The MSLS minimizes the delay, not the maximum load, so the maximum load
#   is not necessarily monotonic in Delta. To avoid missing the minimum:
#     - coarse scan: Delta = 0, 10, 20, ..., 600 Mb/s;
#     - fine scan:   every integer Delta (1 Mb/s step) from 0 up to the
#                    smallest feasible Delta of the coarse scan.
#   Every MSLS run uses the same seed (1) and the same number of cycles
#   (numIterations), so the runs differ only in the capacities.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file, GreedyRandomized.R)
#   module 3/scripts_helper/  <- course scripts (lsroute_aux.R,
#                                shortestpath.R, BuildNeighbour.R, Evaluate.R)
#   module 3/images/          <- figures (created if it does not exist)
#
# HOW TO RUN
#   In a terminal, inside the scripts folder:   Rscript E4c_UniformIncrement.R
#   It needs E4b_results_seed1.RData (written by "Rscript E4b_MSLS.R") for
#   the comparison with solution B of Exercise 4b. The runs for the
#   different values of Delta are independent and are done in parallel
#   (package parallel, numCores below).
#   Running time: about 20 minutes with 10 cores.
#
# OUTPUT
#   Console: maximum load and delay for each Delta, smallest feasible Delta,
#            links that keep the increment, total capacity added and the
#            check with the final capacities
#   File:    E4c_UniformIncrement_results.RData
#   Figures: ../images/E4c_increment_scan.jpeg   max load vs Delta
#            ../images/E4c_increment_loads.jpeg  link loads (4b vs 4c)
# ======================================================================
helperDir="../scripts_helper"
auxFile=list.files(helperDir,pattern="^lsroute_aux\\.R$",recursive=TRUE,full.names=TRUE)
if (length(auxFile)==0) stop("lsroute_aux.R not found in ",normalizePath(helperDir,mustWork=FALSE))
courseDir=dirname(auxFile[1])
source(file.path(courseDir,"lsroute_aux.R"))
source(file.path(courseDir,"shortestpath.R"))
source(file.path(courseDir,"BuildNeighbour.R"))
source(file.path(courseDir,"Evaluate.R"))
source("GreedyRandomized.R")
library(parallel)
dir.create("../images",showWarnings=FALSE)

seed=1             #Same seed in every MSLS run
numIterations=10   #Same number of MSLS cycles in every run
MaxLoad=0.7        #Maximum allowed link load (strictly below)
numCores=min(10,detectCores())
numNodes=nrow(R); numRoutes=numNodes^2-numNodes
StartTime=Sys.time()

#MSLS of Exercise 4b (E4b_MSLS.R / lsroute_B.R) as a function of the link
#capacities Mu (packets/s, a number or a matrix with one value per link).
#Solutions with a maximum load above 1 are ignored, as in 4b.
MSLS=function(Mu) {
  set.seed(seed)
  GlobalBest=Inf; GlobalBestSolution=NULL
  for (iter in 1:numIterations) {
    CurrentSolution=GreedyRandomized(R,Tr,L,Mu)
    CurrentObjective=Evaluate(CurrentSolution,Tr,R,Mu)
    CurrentAvgDelay=CurrentObjective[1]
    if (CurrentObjective[2]>1) next
    rep=TRUE
    while (rep==TRUE) {
      NeighbourBest=Inf
      for (i in 1:numRoutes) { #Iterates over neighbor solutions
        NeighbourSolution=BuildNeighbour(CurrentSolution,i,R,Tr,L,Mu)
        NeighbourObjective=Evaluate(NeighbourSolution,Tr,R,Mu)
        if (NeighbourObjective[2]>1) next
        if (NeighbourObjective[1]<NeighbourBest) {
          NeighbourBest=NeighbourObjective[1]
          NeighbourBestSolution=NeighbourSolution
        }
      }
      if (NeighbourBest<CurrentAvgDelay) {
        CurrentAvgDelay=NeighbourBest
        CurrentSolution=NeighbourBestSolution
      } else {
        rep=FALSE
      }
    }
    if (CurrentAvgDelay<GlobalBest) {
      GlobalBestSolution=CurrentSolution
      GlobalBest=CurrentAvgDelay
    }
  }
  list(Solution=GlobalBestSolution,Objective=Evaluate(GlobalBestSolution,Tr,R,Mu))
}

#Rates matrix (packets/s) of a routing solution
LinkRates=function(Routes) {
  Rates=matrix(0,numNodes,numNodes)
  for (r in Routes) {
    ODRate=Tr[r[1],r[length(r)]]*1e6/8e3
    for (k in 1:(length(r)-1)) Rates[r[k],r[k+1]]=Rates[r[k],r[k+1]]+ODRate
  }
  Rates
}
Mbps=function(Rates) Rates*8e3/1e6     #packets/s -> Mb/s
MuOf=function(CapMbps) CapMbps*1e6/8e3 #Mb/s -> packets/s

#Runs the MSLS for a vector of increments (in parallel) and returns a table
RunIncrements=function(Deltas) {
  res=mclapply(Deltas,function(d) MSLS(MuOf(1000+d)),mc.cores=numCores)
  for (k in seq_along(Deltas)) Runs[[as.character(Deltas[k])]]<<-res[[k]]
  data.frame(Delta=Deltas,
             Delay_ms=sapply(res,function(r) 1e3*r$Objective[1]),
             MaxLoad=sapply(res,function(r) r$Objective[2]))
}
Runs=list() #MSLS result of each Delta (routing and objective)

# ------------------------------------------- steps 1-3: scan of Delta
cat(sprintf("MSLS: seed %d, %d cycles per run; %d cores\n\n",seed,numIterations,numCores))
cat("Coarse scan: Delta = 0, 10, ..., 600 Mb/s\n")
Coarse=RunIncrements(seq(0,600,by=10))
print(Coarse,digits=6,row.names=FALSE)
FirstCoarse=min(Coarse$Delta[Coarse$MaxLoad<MaxLoad])
cat(sprintf("\nSmallest feasible Delta in the coarse scan: %d Mb/s\n",FirstCoarse))
cat(sprintf("Coarse values above it that are NOT feasible: %s\n",
            paste(Coarse$Delta[Coarse$Delta>FirstCoarse & Coarse$MaxLoad>=MaxLoad],collapse=", ")))

cat(sprintf("\nFine scan: every integer Delta from 0 to %d Mb/s\n",FirstCoarse))
FineDeltas=setdiff(0:FirstCoarse,Coarse$Delta)
Fine=RunIncrements(FineDeltas)
Scan=rbind(Coarse,Fine); Scan=Scan[order(Scan$Delta),]
Scan$Feasible=Scan$MaxLoad<MaxLoad
DeltaStar=min(Scan$Delta[Scan$Feasible])
cat(sprintf("Runs in total: %d\n",nrow(Scan)))
cat("Fine scan near the smallest feasible value:\n")
print(Scan[Scan$Delta>=DeltaStar-15 & Scan$Delta<=DeltaStar+10,],digits=6,row.names=FALSE)
cat(sprintf("Feasible Delta values in [0, %d]: %s\n",FirstCoarse,
            paste(Scan$Delta[Scan$Feasible & Scan$Delta<=FirstCoarse],collapse=" ")))
cat(sprintf("\nSMALLEST FEASIBLE INCREMENT: Delta* = %d Mb/s (all links at %d Mb/s)\n",
            DeltaStar,1000+DeltaStar))
cat(sprintf("  max load %.4f, average delay %.4f ms\n",
            Runs[[as.character(DeltaStar)]]$Objective[2],1e3*Runs[[as.character(DeltaStar)]]$Objective[1]))

# ---------------------------------------- step 4: links that keep it
SolStar=Runs[[as.character(DeltaStar)]]$Solution
RatesStar=LinkRates(SolStar); TrafStar=Mbps(RatesStar)
cat(sprintf("\nLinks with traffic in the routing of Delta*: %d of %d (min %.0f Mb/s)\n",
            sum(R==1 & TrafStar>0),sum(R),min(TrafStar[R==1])))
Keep=R==1 & TrafStar>=MaxLoad*1000 #links that are not below 70% at 1000 Mb/s
CapFinal=matrix(1000,numNodes,numNodes); CapFinal[Keep]=1000+DeltaStar
MuFinal=MuOf(CapFinal)
lk=which(Keep,arr.ind=TRUE); lk=lk[order(-TrafStar[lk]),,drop=FALSE]
cat("Links that keep the increment (traffic >= 700 Mb/s):\n")
for (k in seq_len(nrow(lk)))
  cat(sprintf("  link %2d->%2d: %.0f Mb/s -> capacity %d Mb/s, load %.2f%% (at 1000 Mb/s: %.1f%%)\n",
              lk[k,1],lk[k,2],TrafStar[lk[k,,drop=FALSE]],1000+DeltaStar,
              100*TrafStar[lk[k,,drop=FALSE]]/(1000+DeltaStar),TrafStar[lk[k,,drop=FALSE]]/10))
Added=sum(CapFinal[R==1]-1000)
cat(sprintf("TOTAL CAPACITY ADDED: %d Mb/s on %d links (%.2f%% of %d Mb/s); previous version of 4c: 45 Mb/s\n",
            Added,nrow(lk),100*Added/(1000*sum(R)),1000*sum(R)))
cat(sprintf("Uniform increment on all %d links would add: %d Mb/s\n",sum(R),DeltaStar*sum(R)))
EvalStarFinal=Evaluate(SolStar,Tr,R,MuFinal)
cat(sprintf("Routing of Delta* with the final capacities: delay %.4f ms, max load %.4f\n",
            1e3*EvalStarFinal[1],EvalStarFinal[2]))

# ------------------------------- check: MSLS with the final capacities
cat("\nCHECK: MSLS again with the final capacities (same seed and cycles)\n")
Check=MSLS(MuFinal)
RatesCheck=LinkRates(Check$Solution)
SameRoutes=mapply(identical,lapply(SolStar,as.numeric),lapply(Check$Solution,as.numeric))
cat(sprintf("  delay %.4f ms, max load %.4f; routes equal to those of Delta*: %d of %d\n",
            1e3*Check$Objective[1],Check$Objective[2],sum(SameRoutes),numRoutes))
cat(sprintf("  Maximum load below 70%%: %s\n",Check$Objective[2]<MaxLoad))
w=order(-(RatesCheck/MuFinal)[R==1])[1:5]; lw=which(R==1,arr.ind=TRUE)[w,]
cat("  Most loaded links:\n")
for (k in 1:5) cat(sprintf("    link %2d->%2d: %.0f Mb/s on %.0f Mb/s (%.2f%%)\n",lw[k,1],lw[k,2],
                           Mbps(RatesCheck)[lw[k,,drop=FALSE]],CapFinal[lw[k,,drop=FALSE]],
                           100*(RatesCheck/MuFinal)[lw[k,,drop=FALSE]]))
if (any(!SameRoutes)) {
  d=which(!SameRoutes)
  cat("  Routes that changed:\n")
  for (k in d) cat(sprintf("    %s  ->  %s\n",paste(SolStar[[k]],collapse="-"),
                           paste(Check$Solution[[k]],collapse="-")))
}

# ------------------------------------------- comparison with 4b (seed 1)
load("E4b_results_seed1.RData") #GlobalBestSolution, GlobalBestAll (solution B)
SolB=GlobalBestSolution; RatesB=LinkRates(SolB); EvalB=Evaluate(SolB,Tr,R,1e9/8e3)
ChangedB=sum(!mapply(identical,lapply(SolB,as.numeric),lapply(SolStar,as.numeric)))
PropDelay=function(Routes) sum(sapply(Routes,function(r)
  Tr[r[1],r[length(r)]]*sum(L[cbind(r[-length(r)],r[-1])])*1e3/3e8))/sum(Tr)
Hops=function(Routes) sum(sapply(Routes,function(r) Tr[r[1],r[length(r)]]*(length(r)-1)))/sum(Tr)
cat("\nCOMPARISON                     4b (solution B)    4c (Delta*, final capacities)\n")
cat(sprintf("  Average delay (ms)           %.4f             %.4f\n",1e3*EvalB[1],1e3*EvalStarFinal[1]))
cat(sprintf("    propagation (ms)           %.4f             %.4f\n",1e3*PropDelay(SolB),1e3*PropDelay(SolStar)))
cat(sprintf("    queuing+transmission (ms)  %.4f             %.4f\n",
            1e3*(EvalB[1]-PropDelay(SolB)),1e3*(EvalStarFinal[1]-PropDelay(SolStar))))
cat(sprintf("  Maximum link load            %.4f             %.4f\n",EvalB[2],EvalStarFinal[2]))
cat(sprintf("  Links at or above 70%%        %d                 %d\n",
            sum((RatesB/(1e9/8e3))[R==1]>=MaxLoad),sum((RatesStar/MuFinal)[R==1]>=MaxLoad)))
cat(sprintf("  Average number of hops       %.2f               %.2f\n",Hops(SolB),Hops(SolStar)))
cat(sprintf("  Routes different from B: %d of %d\n",ChangedB,numRoutes))
cat(sprintf("\nRunning time: %.1f minutes\n",as.numeric(difftime(Sys.time(),StartTime,units="mins"))))

save(Scan,DeltaStar,FirstCoarse,SolStar,RatesStar,CapFinal,Keep,Added,EvalStarFinal,
     Check,SameRoutes,EvalB,seed,numIterations,file="E4c_UniformIncrement_results.RData")

# ---------------------------------------------------------------- figures
#Figure 1: maximum link load of the MSLS solution as a function of Delta
jpeg("../images/E4c_increment_scan.jpeg",width=2200,height=950,res=200)
par(mfrow=c(1,2),mar=c(4.5,4.5,2,1),las=1)
plot(Scan$Delta,100*Scan$MaxLoad,pch=16,cex=0.4,col=ifelse(Scan$Feasible,"#257de0","grey50"),
     xlab=expression("Increment "*Delta*" (Mb/s)"),ylab="Maximum link load (%)",main="All values tested")
abline(h=100*MaxLoad,lty=2); abline(v=DeltaStar,lty=3,col="#d62728")
zoom=Scan[Scan$Delta>=DeltaStar-40 & Scan$Delta<=DeltaStar+40,]
plot(zoom$Delta,100*zoom$MaxLoad,type="b",pch=16,cex=0.6,col=ifelse(zoom$Feasible,"#257de0","grey50"),
     xlab=expression("Increment "*Delta*" (Mb/s)"),ylab="Maximum link load (%)",
     main=bquote("Zoom around "*Delta^"*"==.(DeltaStar)*" Mb/s"))
abline(h=100*MaxLoad,lty=2); abline(v=DeltaStar,lty=3,col="#d62728")
legend("topright",bty="n",cex=0.8,pch=c(16,16,NA,NA),lty=c(NA,NA,2,3),
       col=c("grey50","#257de0","black","#d62728"),
       legend=c("Max load >= 70%","Max load < 70%","70% limit",expression("Smallest feasible "*Delta)))
dev.off()

#Figure 2: link loads of solution B (4b) and of the final solution of 4c
jpeg("../images/E4c_increment_loads.jpeg",width=1800,height=1000,res=200)
par(mar=c(4.5,4.5,1,1),las=1)
lB=sort(100*(RatesB/(1e9/8e3))[R==1],decreasing=TRUE)
lC=sort(100*(RatesStar/MuFinal)[R==1],decreasing=TRUE)
plot(lB,type="h",lwd=4,col="#f47230",ylim=c(0,100),xlab="Links (sorted by load)",ylab="Link load (%)")
points(seq_along(lC)+0.35,lC,type="h",lwd=4,col="#257de0")
abline(h=100*MaxLoad,lty=2)
legend("topright",bty="n",lwd=c(4,4,1),lty=c(1,1,2),col=c("#f47230","#257de0","black"),
       legend=c(sprintf("Solution B of 4b: max %.1f%%",100*EvalB[2]),
                sprintf("Exercise 4c: max %.2f%%",100*EvalStarFinal[2]),"70% limit"))
dev.off()
