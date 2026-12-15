# ======================================================================
# DDRS - Lab 3 - Exercise 6: cost model of a leased-circuit telephone link
# ======================================================================
# WHAT IT DOES
#   A telephone company leases K circuits for D euros per year and circuit
#   (d = 100*D/(365*24*60) cents per minute per circuit). Calls arrive as a
#   Poisson process (lambda = 2 calls/min), last an exponential time with
#   mean 1/mu = 5 min, and pay c = 5 cents per minute. The system is an
#   M/M/K/K queue (CTMC with states i = 0..K calls in progress), and the
#   long-run net revenue per minute is (CTMC cost model, "Cost models"
#   slides):
#       g(K) = sum_i r(i) pi_i,   r(i) = i*c - K*d
#            = c*rho*(1 - PB(K)) - K*d,   rho = lambda/mu,  PB = Erlang B
#   The script:
#     1. computes g(K) for K = 1..30, in both ways (sum over the states of
#        the CTMC and closed formula), and finds the K that maximizes it;
#     2. computes the blocking probability of the optimal K and compares it
#        with a grade of service of 1%;
#     3. evaluates three measures to reach a blocking of 1% or less:
#        (a) lease the smallest K with PB <= 1% (and see the revenue lost);
#        (b) raise the price c until the optimal K has PB <= 1%;
#        (c) lower the leasing cost D until the optimal K has PB <= 1%.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/   <- our scripts (this file)
#   module 3/images/    <- figures (created if it does not exist)
#
# HOW TO RUN
#   In a terminal, inside the scripts folder:   Rscript E6_CostModel.R
#   Running time: about 1 second.
#
# OUTPUT
#   Console: table of g(K) and PB(K), optimal K, blocking, measures
#   Figure:  ../images/E6_net_revenue.jpeg  net revenue and blocking vs K
#
# EXPECTED RESULTS (report, Exercise 6)
#   Optimal K = 12: g = 21.18 cents/minute = 111333 euros/year, PB = 11.97%
#   PB <= 1%: K = 18 (PB = 0.71%), g = 80923 euros/year (-27.3%)
#   Optimal K with PB <= 1% needs c >= 32.77 cents/min or D <= 1525 euros
# ======================================================================
dir.create("../images",showWarnings=FALSE)

# ---------------------------------------------------------------- data
lambda=2            #Call arrival rate (calls/minute)
mu=1/5              #1/mean call duration (1/minute)
c=5                 #Price (cents per minute of call)
D=10000             #Leasing cost (euros per year and circuit)
GoS=0.01            #Target blocking probability (grade of service)
rho=lambda/mu       #Offered traffic (Erlang)
MinPerYear=365*24*60
LeaseCost=function(D) 100*D/MinPerYear  #d: cents per minute per circuit
Kmax=30

# Erlang B formula, with the stable recursion B(0)=1,
# B(k) = rho*B(k-1)/(k + rho*B(k-1))
ErlangB=function(rho,K) {
  B=1
  for (k in seq_len(K)) B=rho*B/(k+rho*B)
  B
}

# Net revenue per minute (cents), summing over the states of the CTMC:
# pi_i = (rho^i/i!)/sum_j(rho^j/j!), r(i) = i*c - K*d
NetRevenueCTMC=function(K,c,D) {
  i=0:K
  pi=(rho^i/factorial(i))/sum(rho^i/factorial(i))
  sum((i*c-K*LeaseCost(D))*pi)
}
# Same with the closed formula g(K) = c*rho*(1-PB) - K*d
NetRevenue=function(K,c,D) c*rho*(1-ErlangB(rho,K))-K*LeaseCost(D)
OptimalK=function(c,D) which.max(sapply(1:Kmax,NetRevenue,c=c,D=D))
ToEurosYear=function(g) g*MinPerYear/100   #cents/minute -> euros/year

# ------------------------------------------------- 1. optimal K
d=LeaseCost(D)
cat(sprintf("rho = %g Erlang, d = %.4f cents/minute/circuit\n",rho,d))
cat(sprintf("Maximum possible revenue (no blocking, no cost): c*rho = %g cents/minute\n\n",c*rho))
K=1:Kmax
gCTMC=sapply(K,NetRevenueCTMC,c=c,D=D)
g=sapply(K,NetRevenue,c=c,D=D)
PB=sapply(K,function(k) ErlangB(rho,k))
cat(sprintf("Largest difference between the two ways of computing g(K): %.2e\n\n",max(abs(g-gCTMC))))
Tab=data.frame(K=K,PB_pct=round(100*PB,3),Revenue=round(c*rho*(1-PB),3),
               Cost=round(K*d,3),g_cents_min=round(g,3),g_euros_year=round(ToEurosYear(g)))
print(Tab,row.names=FALSE)

Kopt=OptimalK(c,D)
cat(sprintf("\nOPTIMAL K = %d: g = %.4f cents/minute = %.0f euros/year; blocking = %.2f%%\n",
            Kopt,g[Kopt],ToEurosYear(g[Kopt]),100*PB[Kopt]))
cat(sprintf("  revenue %.3f cents/min, leasing cost %.3f cents/min, revenue lost by blocking %.3f cents/min\n",
            c*rho*(1-PB[Kopt]),Kopt*d,c*rho*PB[Kopt]))
cat(sprintf("  g(K-1) = %.4f, g(K+1) = %.4f cents/minute\n",g[Kopt-1],g[Kopt+1]))
cat(sprintf("  Marginal revenue of circuit K: c*rho*(PB(K-1)-PB(K)) = %.3f; of circuit K+1: %.3f (d = %.3f)\n",
            c*rho*(PB[Kopt-1]-PB[Kopt]),c*rho*(PB[Kopt]-PB[Kopt+1]),d))
cat(sprintf("  Carried traffic %.2f Erlang -> circuit occupancy %.1f%%\n",
            rho*(1-PB[Kopt]),100*rho*(1-PB[Kopt])/Kopt))

# ------------------------------------------- 2-3. measures for PB <= 1%
cat(sprintf("\nMEASURES TO REACH A BLOCKING PROBABILITY <= %g%%\n",100*GoS))
Kgos=min(which(PB<=GoS))
cat(sprintf("(a) Smallest K with PB <= 1%%: K = %d (PB = %.3f%%), g = %.4f cents/min = %.0f euros/year\n",
            Kgos,100*PB[Kgos],g[Kgos],ToEurosYear(g[Kgos])))
cat(sprintf("    loss relative to the optimum: %.0f euros/year (%.1f%%)\n",
            ToEurosYear(g[Kopt]-g[Kgos]),100*(1-g[Kgos]/g[Kopt])))
#(b) smallest price (step 0.01 cent) whose optimal K has PB <= 1%
cs=seq(c,50,by=0.01)
cNeed=cs[which(sapply(cs,function(x) ErlangB(rho,OptimalK(x,D))<=GoS))[1]]
Kc=OptimalK(cNeed,D)
cat(sprintf("(b) Price needed: c >= %.2f cents/minute (optimal K = %d, PB = %.3f%%, g = %.0f euros/year)\n",
            cNeed,Kc,100*ErlangB(rho,Kc),ToEurosYear(NetRevenue(Kc,cNeed,D))))
#(c) largest leasing cost (step 1 euro) whose optimal K has PB <= 1%
Ds=seq(D,0,by=-1)
DNeed=Ds[which(sapply(Ds,function(x) ErlangB(rho,OptimalK(c,x))<=GoS))[1]]
KD=OptimalK(c,DNeed)
cat(sprintf("(c) Leasing cost needed: D <= %d euros/year/circuit (d = %.4f; optimal K = %d, PB = %.3f%%, g = %.0f euros/year)\n",
            DNeed,LeaseCost(DNeed),KD,100*ErlangB(rho,KD),ToEurosYear(NetRevenue(KD,c,DNeed))))

# ---------------------------------------------------------------- figure
jpeg("../images/E6_net_revenue.jpeg",width=2200,height=950,res=200)
par(mfrow=c(1,2),mar=c(4.5,4.5,2,1),las=1)
plot(K,g,type="b",pch=16,cex=0.7,col="#257de0",xlab="Number of circuits K",
     ylab="Net revenue g(K) (cents/minute)",main="Net revenue per minute")
abline(h=0,col="grey60")
points(Kopt,g[Kopt],pch=16,cex=1.6,col="#d62728")
points(Kgos,g[Kgos],pch=17,cex=1.4,col="black")
legend("bottomleft",bty="n",cex=0.8,pch=c(16,16,17),col=c("#257de0","#d62728","black"),
       legend=c("g(K)",sprintf("Optimum: K = %d",Kopt),sprintf("PB <= 1%%: K = %d",Kgos)))
plot(K,100*PB,type="b",pch=16,cex=0.7,col="#257de0",log="y",xlab="Number of circuits K",
     ylab="Blocking probability (%)",main="Blocking probability (Erlang B)",yaxt="n")
axis(2,at=c(0.001,0.01,0.1,1,10,100),labels=c("0.001","0.01","0.1","1","10","100"))
abline(h=100*GoS,lty=2)
points(Kopt,100*PB[Kopt],pch=16,cex=1.6,col="#d62728")
points(Kgos,100*PB[Kgos],pch=17,cex=1.4,col="black")
dev.off()
