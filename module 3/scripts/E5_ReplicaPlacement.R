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
#   Formulation of the class (video "Replica placement", slides 43-44),
#   binary ILP solved with lpSolve (s = node, i = server location):
#     z_i       = 1 if node i is a server location
#     g_s^i     = 1 if node s is served by the server at node i
#     delta_s^i = path delay from node s to node i (delta_s^s = 0)
#     min  sum_s sum_i delta_s^i g_s^i            (sum of the path delays)
#     s.t. sum_i z_i = R                          (R server locations)
#          sum_i g_s^i = 1         for each s     (one server per node)
#          g_s^i <= z_i            for each s, i  (only server locations serve)
#   In the code, R is numServers, delta_s^i is Delays[s,i] and g_s^i is the
#   variable in column G(s,i). The function ReplicaPlacement() works for any
#   network (matrix of link delays) and any number of servers. The script:
#     1. tests it on the 4-node example of the class (line 1-2-3-4 with link
#        delays 1, 1, 3), whose solutions are in the class tables;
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
#   Running time: about 5 seconds.
#
# OUTPUT
#   Console: class example (path delays, LP solution, value of every set of
#            servers, to compare with the class tables), and for 1 to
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

#Optimal replica placement for a matrix of link delays L and a number of
#servers numServers (R in the class). Variables: z_1..z_n, then g_s^i in the
#order g_1^1, g_1^2, ..., g_1^n, g_2^1, ..., g_n^n (node s, server i:
#column numNodes + (s-1)*numNodes + i)
ReplicaPlacement=function(L,numServers) {
  numNodes=nrow(L) #Total number of nodes
  Delays=DelayMatrix(L)

  numVars_Z=numNodes #Number of variables of z type
  numVars_G=numNodes^2 #Number of variables of g type
  numVars=numVars_Z+numVars_G #Total number of variables
  numConstraints=1+numNodes+numNodes^2 #Total number of constraints
  G=function(s,i) numVars_Z+(s-1)*numNodes+i #Column of variable g_s^i

  #Objective: sum of delta_s^i g_s^i (sum of the path delays)
  C=c(rep(0,numVars_Z),as.vector(t(Delays))) #Delays[s,i] in the order of g

  A=matrix(0,nrow=numConstraints,ncol=numVars)
  cd=rep("",numConstraints); B=rep(0,numConstraints)
  #Constraint 1: sum_i z_i = R (number of server locations)
  A[1,1:numVars_Z]=1; cd[1]="="; B[1]=numServers
  #Constraints 2..numNodes+1: sum_i g_s^i = 1 (each node s has one server)
  for (s in 1:numNodes) {
    A[1+s,G(s,1:numNodes)]=1; cd[1+s]="="; B[1+s]=1
  }
  #Remaining constraints: g_s^i <= z_i, i.e. g_s^i - z_i <= 0 (node s can
  #only be served by node i if node i is a server location)
  row=1+numNodes
  for (s in 1:numNodes) {
    for (i in 1:numNodes) {
      row=row+1
      A[row,G(s,i)]=1; A[row,i]=-1; cd[row]="<="; B[row]=0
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
# 1. Test with the example of the class (video "Replica placement"):
#    line 1-2-3-4 with link delays 1-2: 1, 2-3: 1, 3-4: 3 (both directions).
#    Class tables: 1 server -> node 2 or 3 (sum 6); 2 servers -> {2,4} (sum 2)
# =====================================================================
Ltest=matrix(0,4,4)
Ltest[1,2]=1; Ltest[2,3]=1; Ltest[3,4]=3
Ltest=Ltest+t(Ltest)
cat("=== CLASS EXAMPLE (line 1-2-3-4, link delays 1, 1, 3) ===\nPath delays delta_s^i:\n")
print(DelayMatrix(Ltest))
for (k in 1:2) {
  s=ReplicaPlacement(Ltest,k); e=Enumerate(s$Delays,k)
  cat(sprintf("\n%d server(s): lpSolve status %d, servers {%s}, optimal value %g\n",
              k,s$status,paste(s$Servers,collapse=","),s$Value))
  cat("  Node served by:",paste0(1:4,"->",s$ServedBy),"\n")
  cat("  Enumeration (value of each set of servers, as in the class tables):\n")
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