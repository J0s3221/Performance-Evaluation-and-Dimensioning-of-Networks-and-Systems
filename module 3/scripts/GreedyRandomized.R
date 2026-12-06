# ======================================================================
# DDRS - Lab 3 - Exercise 4b: greedy randomized construction (our code)
# ======================================================================
# Function GreedyRandomized(R, Tr, L, Mu), called in each cycle of the MSLS
# (lsroute_B.R / E4b_MSLS.R) to build an initial solution.
# This file only defines the function: it is not run on its own. It is
# loaded by E4b_MSLS.R with source("GreedyRandomized.R"), so it must be in
# the same folder (scripts). It uses ShortestPath() of shortestpath.R.
#   Inputs:  R  topology matrix, Tr traffic matrix (Mb/s),
#            L  link lengths (km), Mu link capacity (packets/s)
#   Output:  list with the route (sequence of nodes) of each OD pair, in the
#            same order as lsroute_A.R (i = 1..17, j = 1..17, i != j)
# ======================================================================
GreedyRandomized=function(R,Tr,L,Mu) {
  #Builds a routing solution from scratch with a greedy randomized strategy:
  #the flows are processed in a random order, and each flow is routed on the
  #path of minimum delay, given the flows that were already routed. The link
  #costs are the link delays (Kleinrock approximation: M/M/1 delay plus
  #propagation delay), computed with the rates of the flows already routed.
  #Returns a list with the paths (sequences of nodes) of all flows.
  numNodes=nrow(R) #Total number of nodes
  numODPairs=numNodes^2-numNodes #Total number of OD pairs
  numRoutes=numODPairs #Total number of routes (one per OD pair)

  #List of OD pairs, in the same order used in lsroute_A.R
  Origins=c(); Destinations=c()
  for (i in 1:numNodes) {
    for (j in 1:numNodes) {
      if (i!=j) {
        Origins=c(Origins,i)
        Destinations=c(Destinations,j)
      }
    }
  }

  Routes=vector("list",numRoutes) #Initializes list that stores the routes
  Rates=matrix(rep(0,len=numNodes^2),nrow=numNodes) #Initializes matrix of link rates

  Order=sample(numRoutes) #Random order for processing the flows
  for (r in Order) {
    o=Origins[r] #Origin of the flow
    d=Destinations[r] #Destination of the flow
    #Link costs: delays of the links with the flows already routed
    DelSys=1/(Mu-Rates);DelSys[DelSys<0]=Inf #M/M/1 delay (Inf if overloaded)
    LinkDelays=DelSys+L*1e3/3e8 #Link average delays (queuing + propagation)
    LinkDelays[R==0]=Inf #Link average delay is infinity if there is no link
    #Path of minimum delay for this flow (Dijkstra)
    RouteCost=ShortestPath(LinkDelays,o,d)
    thisRoute=RouteCost[-length(RouteCost)] #Extracts path from vector
    Routes[[r]]=thisRoute #Stores the route
    ODRate=Tr[o,d]*1e6/8e3 #Rate of the flow in packets/second
    for (k in 1:(length(thisRoute)-1)) { #Installs the rate of the flow in its links
      Rates[thisRoute[k],thisRoute[k+1]]=Rates[thisRoute[k],thisRoute[k+1]]+ODRate
    }
  }
  return(Routes)
}