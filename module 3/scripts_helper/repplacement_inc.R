#Determines the optimal server locations for replica replacement, considering
#that the link delays are proportional to their kilometric length. Input is the
#number of server locations (numServers) and the matrix of kilometric distances
#(matrix L)

source("lsroute_aux.R")
source("shortestpath.R")
require(lpSolve)

numServers=1 #Number of server locations for replica placement

numNodes=nrow(L) #Total number of nodes

#Prepares Costs matrix for ShortestPath function
Costs=L;Costs[L==0]=Inf #Cost is infinity if there is no link

Delays=matrix(rep(0,len=numNodes^2),nrow=numNodes)
for (i in 1:numNodes) {
  for (j in 1:numNodes) {
    if (i!=j) {
      rrr=ShortestPath(Costs,i,j) #Determines shortest path between i and j (and its cost)
      Delays[i,j]=rrr[length(rrr)] #Extracts the shortest path cost
    }
  }
}

numVars_Z=numNodes #Number of variables of z type
numVars_G=numNodes^2 #Number of variables of g type
numVars=numVars_Z+numVars_G #Total number of variables
numConstraints=1+numNodes+numNodes^2 #Total number of constraints

#TO BE COMPLETED

# Find the optimal solution
optimum = lp(direction="min",
             objective.in = C,
             const.mat = A,
             const.dir = cd,
             const.rhs = B,
             all.bin = TRUE)

print(optimum$solution)
print(optimum$objval)