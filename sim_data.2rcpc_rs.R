library(tidyverse)

dirg <- "/Users/Shared/Windows/UCHealth/RA/Project/EPIC-CF/Analysis_Jiayuan/EPIC_Sim/"
setwd(dirg)
##################################################################
## Functions to Read data
##################################################################

long.time <- read.csv("long.data_new.csv")
first.tt <- long.time[,2]
last.tt <- long.time[,3]

####time of first visit and last visit#######
N <- length(last.tt)
#participant ID
id <- rep(1:N)
length(id)

t <- round(first.tt)
tt <- round(last.tt)
k.pa <- (tt-t)*4
kk <- max(k.pa)

###set number of iterations#################################
I <- 201

###############set true values#########################################
c0 <- -2
c1 <- 0.1
c2 <- 0.15
c3 <- 0.1
c4 <- -0.1
Verror <- 1
cp1.mu <- 5
cp1.sd <- 1

### PE association parameters (simulation naming convention)
### ga0: random intercept; ga1-ga3: random slopes; ga4-ga5: change points
ga0 <- 0.20
ga1 <- 0.10
ga2 <- 0.15
ga3 <- -0.10
ga4 <- -0.05
ga5 <- -0.02

### True segment-specific slope association parameters
assoc.s1.true <- (ga1-ga2)/2
assoc.s2.true <- (ga2-ga3)/2
assoc.s3.true <- (ga1+ga3)/2
print(c(assoc.s1=assoc.s1.true,
        assoc.s2=assoc.s2.true,
        assoc.s3=assoc.s3.true))

#############################################################
set.seed(123)

#########################################################################
# Function that generates observations from a NHPP - returns event times
#########################################################################
NHPP <- function(a,b,T){
  mu <- b*T^a
  n <- rpois(1,mu)
  if (n != 0) {
    u <- runif(n,0,1)
    u <- sort(u)
    y <- T*u^(1/a)
    y[length(y)+1] <- T
    y_0 <- rep(NA,length(y))
    for (i in 2:length(y_0)){
      y_0[i] <- y[i-1]
    }
    y_0[which(is.na(y_0)==TRUE)] <- 0
    return(cbind(y_0,y,c(rep(1,length(y)-1),0),n))
  } else {
    return(cbind(0,T,0,n))
  }
}

#########################################################################
# Function that creates an event-times dataset for a Poisson process
#########################################################################
poisson.d <- function(alpha,beta,beta0,x,ga0,ga1,ga2,ga3,ga4,ga5,TTei){
  le <- length(x)
  c_0i <- rnorm(le,0,0.2)
  vi <- exp(ga0*b_0i+c_0i+ga1*b_1i+ga2*b_2i+ga3*b_3i+
              ga4*cp1c+ga5*cp2c)
  
  times <- NHPP(b=vi[1]*exp(beta*x[1])*exp(beta0),a=alpha,T=TTei[1])
  start <- times[,1]
  stop <- times[,2]
  status <- times[,3]
  n.rec <- times[,4]
  id <- rep(1,length(stop))
  xi <- rep(x[1],length(stop))
  Tei <- rep(TTei[1],length(stop))
  for (i in 2:length(x)){
    times2 <- NHPP(b=vi[i]*exp(beta0+beta*x[i]),a=alpha,T=TTei[i])
    start2 <- times2[,1]
    stop2 <- times2[,2]
    status2 <- times2[,3]
    n.rec2 <- times2[,4]
    id <- c(id,rep(i,length(stop2)))
    xi <- c(xi,rep(x[i],length(stop2)))
    Tei <- c(Tei,rep(TTei[i],length(stop2)))
    
    start <- c(start,start2)
    stop <- c(stop,stop2)
    status <- c(status,status2)
    n.rec <- c(n.rec,n.rec2)
  }
  return(data.frame(id,xi,Tei,n.rec,start,stop,status))
}

#######################################################
for (r in 2:I){
  b_0i <- rnorm(N,0,0.3)
  b_1i <- rnorm(N,0,0.2)
  b_2i <- rnorm(N,0,0.2)
  b_3i <- rnorm(N,0,0.2)
  
  cp_1i <- rnorm(N,cp1.mu,cp1.sd)
  cp1c <- cp_1i-cp1.mu
  z <- rbeta(N,3,2)
  cp2.tempi <- z*(21.45-cp_1i)
  cp_2i <- cp_1i+cp2.tempi
  cp2.mu <- cp_1i+0.6*(21.45-cp_1i)
  cp2c <- cp_2i-cp2.mu
  
  X1 <- c(rep(1,N/2),rep(0,N/2))
  ##X1=sample(c(1,0),N, replace=TRUE)
  
  I1 <- matrix(NA,nrow=N,ncol=kk,byrow=TRUE)
  I2 <- matrix(NA,nrow=N,ncol=kk,byrow=TRUE)
  p2 <- matrix(NA,nrow=N,ncol=kk,byrow=TRUE)
  Y <- matrix(NA,nrow=N,ncol=kk,byrow=TRUE)
  X <- matrix(NA,nrow=N,ncol=kk,byrow=TRUE)
  for (i in 1:N){
    X[i,1:k.pa[i]] <- seq(t[i],tt[i]-0.25,0.25)
  }
  
  for (i in 1:N){
    for (j in 1:k.pa[i]){
      I1[i,j] <- ifelse(X[i,j]<cp_1i[i],-1,1)
      I2[i,j] <- ifelse(X[i,j]<cp_2i[i],-1,1)
      eta <- c0+
        (c1+b_1i[i])*(X[i,j]-cp_1i[i])+
        (c2+b_2i[i])*(X[i,j]-cp_1i[i])*I1[i,j]+
        (c3+b_3i[i])*(X[i,j]-cp_2i[i])*I2[i,j]+
        c4*X1[i]+b_0i[i]
      p2[i,j] <- exp(eta)/(1+exp(eta))
      Y[i,j] <- rbinom(Verror,1,p2[i,j])
    }
  }
  
  simdat.pe00 <- poisson.d(alpha=1.8,beta=0.2,beta0=-2,x=X1,
                           ga0=ga0,ga1=ga1,ga2=ga2,ga3=ga3,
                           ga4=ga4,ga5=ga5,TTei=tt-0.25)
  
  X_df <- as.data.frame(X)
  filename <- paste0("X_data_2rcpc_rs1.",r-2,".csv")
  write.csv(X_df,file=filename,row.names=FALSE)
  
  Y_df <- as.data.frame(Y)
  filename <- paste0("Y_data_2rcpc_rs1.",r-2,".csv")
  write.csv(Y_df,file=filename,row.names=FALSE)
  
  ## Save the true subject-specific change points for recovery analysis
  true_cp <- data.frame(id=1:N, cp1=cp_1i, cp2=cp_2i)
  write.csv(true_cp,
            file=paste0("true_cp_2rcpc_rs1.",r-2,".csv"),
            row.names=FALSE)
  
  simdat.pe_df <- as.data.frame(simdat.pe00)
  filename <- paste0("sim.pe_data_2rcpc_rs1.",r-2,".csv")
  write.csv(simdat.pe_df,file=filename,row.names=FALSE)
}
