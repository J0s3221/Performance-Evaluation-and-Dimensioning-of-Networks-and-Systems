# ======================================================================
# DDRS - Lab 3 - Exercise 5: replica placement
# ======================================================================
# WHAT IT DOES
#   Completes the course script repplacement_inc.R: finds the optimal
#   locations of numServers replica servers in the ISP network of Figure 2
#   of the guide, so that the sum over all nodes of the delay from the node
#   to its (closest) server is minimized. The link delays are proportional
#   to the link lengths, so the delay between two nodes is the length (km)
#   of the shortest path between them (Dijkstra, ShortestPath()).
#   Formulation (binary ILP, solved with lpSolve):
#     z_j  = 1 if there is a server at node j
#     g_ij = 1 if node i is served by the server at node j
#     min  sum_i sum_j d_ij g_ij
#     s.t. sum_j z_j = numServers                 (1 constraint)
#          sum_j g_ij = 1          for each i     (numNodes constraints)
#          g_ij <= z_j             for each i, j  (numNodes^2 constraints)
#   The function ReplicaPlacement() works for any network (matrix of
#   lengths) and any number of servers. The script:
#     1. tests it on a small 4-node example, solved by hand in the report;
#     2. solves the ISP network for 1, 2, 3, 4 and 5 servers;
#     3. checks each optimum by enumerating all the sets of server nodes.
#
# FOLDER LAYOUT (all paths are relative to the scripts folder)
#   module 3/scripts/         <- our scripts (this file)
#   module 3/scripts_helper/  <- course scripts (lsroute_aux.R,
#                                shortestpath.R, repplacement_inc.R)
#   module 3/images/          <- figures (created if it does not exist)
#
# HOW TO RUN
#   Requirement: R with the package lpSolve  (install.packages("lpSolve"))
#   In a terminal, inside the scripts folder:   Rscript E5_ReplicaPlacement.R
#   Running time: a few seconds.
#
# OUTPUT
#   Console: test example (delays, LP solution, enumeration), and for 1 to
#            5 servers the server nodes, the optimal value, the assignment
#            of the nodes and the check by enumeration
#   Figure:  ../images/E5_servers.jpeg  server locations for 1 to 5 servers
# ======================================================================
helperDir="../scripts_helper"
auxFile=list.files(helperDir,pattern="^lsroute_aux\\.R$",recursive=TRUE,full.names=TRUE)
if (length(auxFile)==0) stop("lsroute_aux.R not found in ",normalizePath(helperDir,mustWork=FALSE))
courseDir=dirname(auxFile[1])
source(file.path(courseDir,"lsroute_aux.R"))  #R, L and Tr of the ISP network
source(file.path(courseDir,"shortestpath.R"))
require(lpSolve)
dir.create("../images",showWarnings=FALSE)

#Matrix of delays (here: km of the shortest path) between all pairs of
#nodes, as in repplacement_inc.R
DelayMatrix=function(L) {
  numNodes=nrow(L)
  Costs=L;Costs[L==0]=Inf #Cost is infinity if there is no link
  Delays=matrix(rep(0,len=numNodes^2),nrow=numNodes)
  for (i in 1:numNodes) {
    for (j in 1:numNodes) {
      if (i!=j) {
        rrr=ShortestPath(Costs,i,j) #Shortest path between i and j (and its cost)
        Delays[i,j]=rrr[length(rrr)] #Extracts the shortest path cost
      }
    }
  }
  Delays
}

#Optimal replica placement for a matrix of link lengths L and a number of
#servers numServers. Variables: z_1..z_n, then g_ij in the order
#g_11, g_12, ..., g_1n, g_21, ..., g_nn (column numNodes + (i-1)*numNodes + j)
ReplicaPlacement=function(L,numServers) {
  numNodes=nrow(L) #Total number of nodes
  Delays=DelayMatrix(L)

  numVars_Z=numNodes #Number of variables of z type
  numVars_G=numNodes^2 #Number of variables of g type
  numVars=numVars_Z+numVars_G #Total number of variables
  numConstraints=1+numNodes+numNodes^2 #Total number of constraints
  G=function(i,j) numVars_Z+(i-1)*numNodes+j #Column of variable g_ij

  #Objective: sum of the delays from each node to the server that serves it
  C=c(rep(0,numVars_Z),as.vector(t(Delays))) #g_ij in row-major order

  A=matrix(0,nrow=numConstraints,ncol=numVars)
  cd=rep("",numConstraints); B=rep(0,numConstraints)
  #Constraint 1: number of servers
  A[1,1:numVars_Z]=1; cd[1]="="; B[1]=numServers
  #Constraints 2..numNodes+1: each node is served by exactly one server
  for (i in 1:numNodes) {
    A[1+i,G(i,1:numNodes)]=1; cd[1+i]="="; B[1+i]=1
  }
  #Remaining constraints: node i can only be served by node j if there is
  #a server at node j (g_ij - z_j <= 0)
  row=1+numNodes
  for (i in 1:numNodes) {
    for (j in 1:numNodes) {
      row=row+1
      A[row,G(i,j)]=1; A[row,j]=-1; cd[row]="<="; B[row]=0
    }
  }

  # Find the optimal solution
  optimum = lp(direction="min",
               objective.in = C,
               const.mat = A,
               const.dir = cd,
               const.rhs = B,
               all.bin = TRUE)

  z=round(optimum$solution[1:numVars_Z])
  g=matrix(round(optimum$solution[-(1:numVars_Z)]),nrow=numNodes,byrow=TRUE)
  list(status=optimum$status,Servers=which(z==1),Value=optimum$objval,
       ServedBy=apply(g,1,which.max),Delays=Delays)
}

#Check by enumeration of all sets of server nodes: each node goes to its
#closest server. Returns the optimal value and all optimal sets.
Enumerate=function(Delays,numServers) {
  Sets=combn(nrow(Delays),numServers)
  Values=apply(Sets,2,function(s) sum(apply(Delays[,s,drop=FALSE],1,min)))
  list(Value=min(Values),Optimal=Sets[,abs(Values-min(Values))<1e-9,drop=FALSE],
       Values=Values,Sets=Sets)
}

# =====================================================================
# 1. Test with a small example (hand calculation in the report)
#    4 nodes, links (both directions): 1-2 10 km, 2-3 20 km, 3-4 40 km,
#    2-4 50 km
# =====================================================================
Ltest=matrix(0,4,4)
Ltest[1,2]=10; Ltest[2,3]=20; Ltest[3,4]=40; Ltest[2,4]=50
Ltest=Ltest+t(Ltest)
cat("=== TEST EXAMPLE (4 nodes) ===\nShortest path delays (km):\n")
print(DelayMatrix(Ltest))
for (k in 1:3) {
  s=ReplicaPlacement(Ltest,k); e=Enumerate(s$Delays,k)
  cat(sprintf("\n%d server(s): lpSolve status %d, servers {%s}, optimal value %g km\n",
              k,s$status,paste(s$Servers,collapse=","),s$Value))
  cat("  Node served by:",paste0(1:4,"->",s$ServedBy),"\n")
  cat("  Enumeration (value of each set of servers):\n")
  for (c in 1:ncol(e$Sets))
    cat(sprintf("    {%s}: %g\n",paste(e$Sets[,c],collapse=","),e$Values[c]))
}

# =====================================================================
# 2. ISP network of Figure 2, 1 to 5 servers
# =====================================================================
cat("\n=== ISP NETWORK (17 nodes) ===\n")
numNodes=nrow(L)
Results=list()
for (numServers in 1:5) {
  s=ReplicaPlacement(L,numServers); e=Enumerate(s$Delays,numServers)
  Results[[numServers]]=s
  cat(sprintf("\n%d server(s): lpSolve status %d\n",numServers,s$status))
  cat(sprintf("  Server nodes: {%s}\n",paste(s$Servers,collapse=", ")))
  cat(sprintf("  Optimal value: %g km (average %.1f km = %.3f ms per node)\n",
              s$Value,s$Value/numNodes,1e3*s$Value/numNodes*1e3/3e8))
  dmax=max(s$Delays[cbind(1:numNodes,s$ServedBy)])
  cat(sprintf("  Largest node-server distance: %g km\n",dmax))
  for (j in s$Servers) cat(sprintf("    server %2d serves nodes {%s}\n",j,
                                   paste(which(s$ServedBy==j),collapse=",")))
  cat(sprintf("  Enumeration of %d sets: optimum %g km, optimal sets: %s\n",ncol(e$Sets),e$Value,
              paste(apply(e$Optimal,2,function(x) paste0("{",paste(x,collapse=","),"}")),collapse=" ")))
  #Second best value (to see how close the alternatives are)
  v=sort(unique(round(e$Values,6)))
  cat(sprintf("  Second best value: %g km (+%.1f%%)\n",v[2],100*(v[2]/v[1]-1)))
}
Values=sapply(Results,function(s) s$Value)
cat("\nOptimal value vs number of servers (km):",Values,"\n")
cat("Reduction from k-1 to k servers (km):",-diff(Values),"\n")
cat("Reduction (%):",round(-100*diff(Values)/Values[-5],1),"\n")

# =====================================================================
# Figure: server locations (node positions approximated from Figure 2 of
# the guide, only for drawing)
# =====================================================================
pos=rbind(c(203,192),c(203,355),c(215,435),c(268,403),c(325,320),c(385,507),
          c(408,347),c(538,342),c(518,437),c(558,492),c(572,252),c(583,543),
          c(613,380),c(648,302),c(650,425),c(663,522),c(713,448))
pos[,2]=-pos[,2]
cols=c("#257de0","#f47230","#2ca02c","#9467bd","#d62728")
jpeg("../images/E5_servers.jpeg",width=2400,height=1500,res=200)
par(mfrow=c(2,3),mar=c(0.5,0.5,2,0.5))
for (k in 1:5) {
  s=Results[[k]]
  plot(NA,xlim=range(pos[,1])+c(-20,20),ylim=range(pos[,2])+c(-20,20),asp=1,
       axes=FALSE,xlab="",ylab="",
       main=sprintf("%d server%s: {%s}, %g km",k,ifelse(k>1,"s",""),paste(s$Servers,collapse=","),s$Value))
  lk=which(R==1 & upper.tri(R),arr.ind=TRUE)
  segments(pos[lk[,1],1],pos[lk[,1],2],pos[lk[,2],1],pos[lk[,2],2],col="grey70")
  #colour of each node = colour of its server
  cn=cols[match(s$ServedBy,s$Servers)]
  symbols(pos[,1],pos[,2],circles=rep(13,numNodes),inches=FALSE,add=TRUE,
          bg=ifelse(1:numNodes %in% s$Servers,cn,"white"),fg=cn,lwd=2.5)
  text(pos[,1],pos[,2],1:numNodes,cex=0.75,font=2,
       col=ifelse(1:numNodes %in% s$Servers,"white","black"))
}
par(mar=c(4.5,4.5,2,1),las=1)
plot(1:5,Values,type="b",pch=16,col="#257de0",lwd=2,xlab="Number of servers",
     ylab="Optimal value (km)",main="Optimal value",ylim=c(0,max(Values)*1.1),xaxt="n")
axis(1,at=1:5)
text(1:5,Values,Values,pos=3,cex=0.8)
dev.off()
