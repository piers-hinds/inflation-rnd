# Important functions for inflation project
library(pbivnorm)

# Reads OIS data, returns data frame. Input your working directory as argument.
ReadOIS <- function(wd = getwd(), date_int = FALSE, fileName = "", na = 'NA'){
  setwd(wd)
  if(fileName == ""){
    fileName <- "OIS.csv"
  }
  OISData <- read.csv(fileName, colClasses = c("character", rep("numeric", 30)), header = FALSE, 
                      comment.char = '', na.strings = na)[, 1:31]
  OISYears <- as.numeric(OISData[1,2:ncol(OISData)])
  OISData <- OISData[2:nrow(OISData),]
  colnames(OISData) <- c("Date", as.character(OISYears))
  rownames(OISData) <- as.character(as.numeric(rownames(OISData))-1)
  if(date_int){
    OISData$Date <- as.Date(as.numeric(OISData$Date) - 40091, origin = "2009-10-05")
  }
  else{
    OISData$Date <- as.Date(OISData$Date, format = "%d/%m/%Y")
  }
  OISData <- OISData[!is.na(OISData$Date), ]
  return(OISData)
}

# Reads all option prices for all maturities. Returns a list of dataframes. Each dataframe corresponds
# to a particular maturity. Input working directory as argument.
ReadOptions <- function(wd = getwd(), date_int = FALSE, na='NA', suff = 'Y', total_cols=22){
  setwd(wd)
  sheets <- as.list(paste(1:10, suff, ".csv", sep=""))
  test <- lapply(sheets, read.csv, colClasses = c("character", rep("numeric", total_cols-1)), header = FALSE, comment.char='', 
                 na.strings = na)
  strikes <- as.numeric(test[[1]][1,2:ncol(test[[1]])])
  for(i in 1:10){
    test[[i]] <- test[[i]][2:nrow(test[[i]]), ]
    rownames(test[[i]]) <- as.character(as.numeric(rownames(test[[i]]))-1)
  }
  colNames <- c("Date", as.character(strikes))
  test <- lapply(test, setNames, colNames)
  if(date_int){
    for(i in 1:10){
      test[[i]]$Date <- as.Date(as.numeric(test[[i]]$Date) - 40091, origin = "2009-10-05")
    }
  }
  else {
    for(i in 1:10){
      test[[i]]$Date <- as.Date(test[[i]]$Date, format = "%d/%m/%Y")
    }
  }
  for(i in 1:10){
    test[[i]] <- test[[i]][!is.na(test[[i]]$Date), ]
  }
  names(test) <- paste(1:10, "Y", sep="")
  return(test)
}



# Reads only cap prices, returns list of matrices of cap prices
ReadCap <- function(wd = getwd(), date_int = FALSE, na='NA', suff='Y', num_strikes=10, total_cols=22){
  setwd(wd)
  sheets <- as.list(paste(1:10, suff, ".csv", sep=""))
  test <- lapply(sheets, read.csv, colClasses = c("character", rep("numeric", total_cols-1)), header = FALSE, comment.char='',
                 na.strings=na)
  strikes <- as.numeric(test[[1]][1,2:ncol(test[[1]])])
  for(i in 1:10){
    test[[i]] <- test[[i]][2:nrow(test[[i]]), ]
    rownames(test[[i]]) <- as.character(as.numeric(rownames(test[[i]]))-1)
  }
  colNames <- c("Date", as.character(strikes))
  test <- lapply(test, setNames, colNames)
  for(i in 1:10){
    test[[i]]$Date <- as.Date(test[[i]]$Date, format = "%d/%m/%Y")
  }
  names(test) <- paste(1:10, "Y", sep="")
  Caps <- vector("list", 10)
  for(i in 1:10){
    Caps[[i]] <- as.matrix(test[[i]][, 2:(num_strikes+1)])
    Caps[[i]] <- rm_static_prices(Caps[[i]])
  }
  return(Caps)
}

# Reads only floor prices, returns list of matrices of floor prices
ReadFloor <- function(wd = getwd(), na='NA', suff='Y', num_strikes=10, total_cols=22){
  setwd(wd)
  sheets <- as.list(paste(1:10, suff, ".csv", sep=""))
  test <- lapply(sheets, read.csv, colClasses = c("character", rep("numeric", total_cols-1)), header = FALSE, comment.char='', 
                 na.strings=na)
  strikes <- as.numeric(test[[1]][1,2:ncol(test[[1]])])
  for(i in 1:10){
    test[[i]] <- test[[i]][2:nrow(test[[i]]), ]
    rownames(test[[i]]) <- as.character(as.numeric(rownames(test[[i]]))-1)
  }
  colNames <- c("Date", as.character(strikes))
  test <- lapply(test, setNames, colNames)
  for(i in 1:10){
    test[[i]]$Date <- as.Date(test[[i]]$Date, format = "%d/%m/%Y")
  }
  names(test) <- paste(1:10, "Y", sep="")
  Flo <- vector("list", 10)
  for(i in 1:10){
    Flo[[i]] <- as.matrix(test[[i]][, (num_strikes+2):ncol(test[[i]])])
    Flo[[i]] <- rm_static_prices(Flo[[i]])
  }
  return(Flo)
}

# Reads OIS converts into matrix on bonds up to 10 year maturity
Get10YBonds <- function(wd = getwd(), date_int = FALSE, fileName = "", na='NA'){
  OISData <- ReadOIS(wd, date_int = date_int, fileName = fileName, na=na)
  Bonds <- matrix(NA, nrow = nrow(OISData), ncol = 10)
  for(i in 1:nrow(OISData)){
    for(j in 2:11){
      Bonds[i, (j-1)] <- 1 / ((j-1) * OISData[i, j] / 100 + 1)
    }
  }
  return(Bonds)
}

# Reads inflation swap data, returns data frame.
GetSWIL <- function(wd = getwd(), date_int = FALSE, fileName = "", na='NA'){
  library(naniar)
  setwd(wd)
  if(fileName == ""){
    fileName <- "SWIL.csv"
  }
  SWILData <- read.csv(fileName, colClasses = c("character", rep("numeric", 15)), header = FALSE, comment.char = '', 
                       na.strings = na)[, 1:16]
  SWILYears <- as.numeric(SWILData[1,2:ncol(SWILData)])
  SWILData <- SWILData[2:nrow(SWILData),]
  colnames(SWILData) <- c("Date", as.character(SWILYears))
  rownames(SWILData) <- as.character(as.numeric(rownames(SWILData))-1)
  if(date_int){
    SWILData$Date <- as.Date(as.numeric(SWILData$Date) - 40091, origin = "2009-10-05")
  }
  else{
    SWILData$Date <- as.Date(SWILData$Date, format = "%d/%m/%Y")
  }
  
  SWILData <- data.frame(SWILData %>% replace_with_na_all(condition = ~.x == 9999.0000))
  SWILData <- SWILData[!is.na(SWILData$Date), ]
  return(SWILData)
}


rm_static_prices <- function(df){
  first_df = df[-nrow(df), ]
  second_df = df[-1, ]
  idxs = first_df != second_df
  idxs = rbind(TRUE, idxs)
  new_df = df
  new_df[!idxs] = NA
  return (new_df)
}


# Returns density from implied vol
convexCondition <- function(K, v, fPart, sPart, tau, F_price){
  d1 <- (log(F_price/K) + 0.5*v^2 * tau) / (v * sqrt(tau))
  d2 <- d1 - v * sqrt(tau)
  
  x1 <- dnorm(d2) / (K * v * sqrt(tau))
  x2 <- (2 * d1 * dnorm(d2) * fPart) / v
  x3 <- (K * dnorm(d2) * sqrt(tau) * d1 * d2 * fPart^2) / v
  x4 <- K * dnorm(d2) * sqrt(tau) * sPart
  
  output <- x1 + x2 + x3 + x4 
  return(output)
}

# Returns density from transformed implied vol
convexConditionTransformed <- function(K, v, fPart, sPart, tau, F_price){
  v_imp <- sqrt(log(v))
  d1 <- (log(F_price/K) + 0.5*v_imp^2 * tau) / (v_imp * sqrt(tau))
  d2 <- d1 - v_imp * sqrt(tau)
  
  x1 <- dnorm(d2) / (K * sqrt(log(v)) * sqrt(tau))
  x2 <- (d1 * dnorm(d2) * fPart) / (v * log(v))
  x3 <- (K * dnorm(d2) * sqrt(tau) * (d1 * d2 - 2*log(v) - 1) * fPart^2) / (4 * v^2 * (log(v))^1.5)
  x4 <- K * dnorm(d2) * sqrt(tau) * sPart / (2 * v * sqrt(log(v)))
  
  output <- (x1 + x2 + x3 + x4) 
  return(output)
}

# Returns CDF from transformed implied vol
CDFfromVol <- function(K, v, fpart, tau, F_price){
  v_imp <- sqrt(log(v))
  d1 <- (log(F_price/K) + 0.5*v_imp^2 * tau) / (v_imp * sqrt(tau))
  d2 <- d1 - v_imp * sqrt(tau)
  
  x1 <- -pnorm(d2)
  x2 <- (K * dnorm(d2) * sqrt(tau)) * fpart / (2 * v * sqrt(log(v)))
  return(x1 + x2)
}

# Trapezoidal rule, for two vectors of x and y points. Used for computing moments
TrapArea <- function(x, y){
  n <- length(x)
  sumArea <- 0
  for(i in 1:(n-1)){
    sumArea = sumArea + (x[i+1] - x[i])*(y[i] + y[i+1]) / 2
  }
  return(sumArea)
}

# IGNORE - testing function
CubicTail <- function(x0, y0, f0, a){
  Ma_data <- c(x0^2, 2*x0, 2, x0, 1, 0, 1, 0, 0)
  f <- c(y0 - a*x0^3, f0 - 3*a*x0^2, -6*a*x0)
  Ma <- matrix(data = Ma_data, nrow = 3, ncol = 3)
  Ma.inv <- solve(Ma)
  sol <- Ma.inv %*% f
  return(sol)
}

# IGNORE - testing function
SQRTTail <- function(x0, y0, f0, a){
  Ma_data <- c(x0^(1/3), x0^(-2/3)/3, -2*x0^(-5/3)/9, x0^(1/6), x0^(-5/6)/6, -5*x0^(-11/6)/36, 1, 0, 0)
  f <- c(y0 - a*x0^(1/2), f0 - 0.5*a*x0^(-1/2), 0.25*a*x0^(-3/2))
  Ma <- matrix(data = Ma_data, nrow = 3, ncol = 3)
  Ma.inv <- solve(Ma)
  sol = Ma.inv %*% f
  return(sol)
}

# Returns vector of indicies corresponding to which floor prices to use (less than swap rate)
FloorIndices <- function(k, zone='ea'){
  if(zone == 'ea'){
    if(k < -0.005){
      return(c(1,2,3))
    } else if(k < 0){
      return(c(1,2,3,4))
    } else if(k < 0.005){
      return(c(1,2,3,4,5))
    } else if(k < 0.01){
      return(c(1,2,3,4,5,6))
    } else if(k < 0.015){
      return(c(1,2,3,4,5,6,7))
    } else if(k < 0.02){
      return(c(1,2,3,4,5,6,7,8))
    } else if(k < 0.025){
      return(c(1,2,3,4,5,6,7,8,9))
    } else{
      return(c(1,2,3,4,5,6,7,8,9,10))
    }
  }
  if(zone == 'us'){
    if(k < -0.005){
      return(c(1,2,3))
    } else if(k < 0){
      return(c(1,2,3,4))
    } else if(k < 0.005){
      return(c(1,2,3,4,5))
    } else if(k < 0.01){
      return(c(1,2,3,4,5,6))
    } else if(k < 0.015){
      return(c(1,2,3,4,5,6,7))
    } else if(k < 0.02){
      return(c(1,2,3,4,5,6,7,8))
    } else if(k < 0.025){
      return(c(1,2,3,4,5,6,7,8,9))
    } else if(k < 0.03){
      return(c(1,2,3,4,5,6,7,8,9,10))
    } else if(k < 0.04){
      return(1:11)
    } else{
      return(1:12)
    }
  }
  if (zone=='us_new'){
    floor_strikes = c(-0.02, -0.01, -0.005, 0, 0.005, 0.01, 0.015, 0.02, 0.025, 0.03)
    return(which(floor_strikes < k))
  }
}

# Returns vector of indicies corresponding to which cap prices to use (greater than swap rate)
CapIndices <- function(k, zone='ea'){
  if(zone =='ea'){
    if(k < -0.005){
      return(seq(1,10,1))
    } else if(k < 0){
      return(seq(1,10,1))
    } else if(k < 0.005){
      return(seq(1,10,1))
    } else if(k < 0.01){
      return(seq(1,10,1))
    } else if(k < 0.015){
      return(seq(2,10,1))
    } else if(k < 0.02){
      return(seq(3,10,1))
    } else if(k < 0.025){
      return(seq(4,10,1))
    } else{
      return(seq(5,10,1))
    }
  }
  if(zone == 'us'){
    if(k < -0.010){
      return(seq(1,13,1))
    } else if(k < -0.005){
      return(seq(2,13,1))
    } else if(k < 0){
      return(seq(3,13,1))
    } else if(k < 0.005){
      return(seq(4,13,1))
    } else if(k < 0.010){
      return(seq(5,13,1))
    } else if(k < 0.015){
      return(seq(6,13,1))
    } else if(k < 0.02){
      return(seq(7,13,1))
    } else if (k < 0.025){
      return(seq(8,13,1))
    } else if (k < 0.03){
      return(seq(9,13,1))
    } else if (k < 0.035){
      return(seq(10,13,1))
    } else{
      return(seq(11,13,1))
    }
  }
  if (zone=='us_new'){
    cap_strikes = c(0.01, 0.015, 0.02, 0.025, 0.03, 0.035, 0.04, 0.045, 0.05, 0.06)
    return(which(cap_strikes > k))
  }
  
}

# IGNORE - function testing
GeomSeq <- function(alpha, n){
  sol <- array(alpha, n)
  for(i in 1:n){
    sol[i] <- alpha^(n+1-i)
  }
  return(sol)
}

# IGNORE - function testing
DoubleDecay <- function(alpha, n, nflo){
  sol <- array(NA, n)
  sol[1:nflo] <- rev(GeomSeq(alpha, nflo))
  sol[(nflo+1):n] <- GeomSeq(alpha, n-nflo)
  return(sol)
}

# Reads the event data, returns data frame
ReadEventData <- function(wd = getwd()){
  setwd(wd)
  xtest <- read.csv("EVENT.csv", header = TRUE)
  xtest <- xtest[5:31,1:2]
  xtest$DATE <- as.Date(xtest$DATE, format = "%d-%b-%y")
  colnames(xtest) <- c("Date", "Event")
  return(xtest)
}

# Compute signed area of triangle, used for testing convexity
areaOfTriangle <- function(x){
  x1 <- x[1,]
  x2 <- x[2,]
  x3 <- x[3,]
  areaSum <- x1[1] * (x3[2] - x2[2]) + x2[1] * (x1[2] - x3[2]) + x3[1] * (x2[2] - x1[2])
  return(areaSum)
}

# Tests if three points are convex
convexTest <- function(x){
  if(areaOfTriangle(x) < 0){
    return(TRUE)
  } else {
    return(FALSE)
  }
}

# Takes vector of points, decides if any triplets of points are non-convex
convexCall <- function(combCap){
  combCap <- combCap[!rowSums(!is.finite(combCap)),]
  output <- TRUE
  k <- nrow(combCap)
  for(i in 1:(k-2)){
    x <- combCap[i:(i+2), ]
    if(!convexTest(x)){
      output <- FALSE
    }
  }
  return(output)
}

# Takes vector of points, removes non-convex ones, returns new vector of points
RemoveConvex <- function(combCap){
  k <- nrow(combCap)
  inds <- numeric()
  if(k < 4){return(combCap)}
  for(i in 1:(k-2)){
    x <- combCap[i:(i+2), ]
    if(!convexTest(x)){
      inds <- c(inds, i+1)
    }
  }
  if(length(inds) > 0){
    return(combCap[-inds, ])
  } else {
    return(combCap)
  }
}

# Slice function, used in event data
slice<-function(x,n) {
  N<-length(x);
  lapply(seq(1,N,n),function(i) x[i:min(i+n-1,N)])
}

# Repeats dates a number of times, used in event data
repDates <- function(x, y){
  n <- length(x)
  output <- array(NA, n*y)
  for(i in 1:(n*y)){
    j <- (i-1) %/% y + 1
    output[i] <- x[j]
  }
  return(output)
}

# Weighted correlation - no longer used
cor.wt <- function(x, y, w){
  wmx <- sum(w*x) / sum(w)
  wmy <- sum(w*y) / sum(w)
  wcovxy <- sum(w * (x - wmx) * (y - wmy)) / sum(w)
  wcovxx <- sum(w * (x - wmx) * (x - wmx)) / sum(w)
  wcovyy <- sum(w * (y - wmy) * (y - wmy)) / sum(w)
  wcor <- wcovxy / sqrt(wcovxx * wcovyy)
  return(wcor)
}

# Exponential weights - no longer used
expWeights <- function(n, a){
  out <- array(NA, n)
  for(i in 1:n){
    out[i] <- a^(i-1)
  }
  return(out)
}


JointDensity <- function(u1, u2, rho, f1, f2){
  u1 <- qnorm(u1)
  u2 <- qnorm(u2)
  u <- c(u1, u2)
  R <- matrix(c(1, rho, rho, 1), 2, 2)
  x <- u %*% (solve(R) - diag(2)) %*% u
  return( (1 / (sqrt(1-rho^2))) * exp(-0.5*x) *f1*f2)
}

tCopulaJointDensity <- function(u1, u2, rho, v, f1, f2){
  s1 <- qt(u1, df = v)
  s2 <- qt(u2, df = v)
  n1 <- gamma(0.5*v) * gamma(0.5*v + 1)
  n2 <- (1 + ( (s1^2 + s2^2 - 2*rho*s1*s2) / (v*(1-rho^2)) ) ) ^ (-0.5*(v+2))
  n3 <- sqrt(1 - rho^2) * gamma(0.5*(v+1))^2 * (1 + s1^2 / v)^(-0.5 * (v+1)) * (1 + s2^2 / v)^(-0.5 * (v+1))
  return(f1 * f2 *  (n1 * n2) / n3)
}

qInvGamma <- function(v, x){
  library(zipfR)
  return(v / (2 * Rgamma.inv(a = v/2, y = x, lower = FALSE)))
}

# Density of bivariate normal
dbivnorm <- function(x1, x2, rho){
  Sigma <- matrix(c(1, rho, rho, 1), 2, 2)
  z <- matrix(c(x1, x2), 2, 1)
  return (exp(-0.5 * t(z) %*% solve(Sigma) %*% z) / (2*pi*sqrt(1-rho^2)))
}

gtCopulaJointDensity <- function(u1, u2, rho, v1, v2, f1, f2){
  # x_k's are inverse t cdf of u_k's
  x1 <- qt(u1, df = v1)
  x2 <- qt(u2, df = v2)
  
  # discretisation of [0,1]
  int_domain <- c(seq(0.001, 1, 0.02), 1)
  integrand <- array(NA, length(int_domain))
  
  # Computing the integral
  for(i in 1:length(int_domain)){
    s = int_domain[i]
    w1 = qInvGamma(v1, s)
    w2 = qInvGamma(v2, s)
    # z = 
    z1 = x1 / sqrt(w1)
    z2 = x2 / sqrt(w2)
    # phi =
    phi = dbivnorm(z1, z2, rho = rho)
    # / wk
    integrand[i] = phi / sqrt(w1 * w2)
  }
  int_area = TrapArea(int_domain, integrand)
  return((int_area * f1 * f2) / (dt(x1, df = v1) * dt(x2, df = v2)))
}

gt_integrand <- function(x, u1, u2, rho, v1, v2){
  x1 <- qt(u1, df = v1)
  x2 <- qt(u2, df = v2)
  w1 = qInvGamma(v1, x)
  w2 = qInvGamma(v2, x)
  z1 = x1 / sqrt(w1)
  z2 = x2 / sqrt(w2)
  phi = dbivnorm(z1, z2, rho = rho)
  
  return(phi / sqrt(w1*w2))
}

gtCopulaJointDensity2 <- function(u1, u2, rho, v1, v2, f1, f2){
  x1 <- qt(u1, df = v1)
  x2 <- qt(u2, df = v2)
  int_area = integrate(Vectorize(gt_integrand), lower = 0, upper = 1, 
                       u1 = u1, u2 = u2, rho = rho, v1 = v1, v2 = v2, rel.tol = 0.001)$value
  return((int_area * f1 * f2) / (dt(x1, df = v1) * dt(x2, df = v2)))
}

GaussianCopula <- function(u1, u2, rho){
  u1 <- qnorm(u1)
  u2 <- qnorm(u2)
  return(pbivnorm(u1, u2, rho))
}

JointDist <- function(cdf1, cdf2, rho){
  n <- nrow(cdf1)
  m <- nrow(cdf2)
  out <- matrix(NA, n, m)
  for(i in 1:n){
    for(j in 1:m){
      out[i, j] <- GaussianCopula(cdf1[i, 2], cdf1[j, 2], rho)
    }
  }
  return(out)
}

# The following functions are not used anymore, but are still included because sometimes they can be useful.



sigma3 <- function(s1, s2, rho){
  n <- nrow(s1)
  m <- nrow(s2)
  K1 <- s1[,1]
  K2 <- s2[,1]
  s1 <- s1[,2]
  s2 <- s2[,2]
  s3 <- matrix(NA, n, m)
  for(i in 1:n){
    for(j in 1:m){
      s3[i,j] <- sqrt(s1[i]^2 + 0.5*s2[j]^2 - sqrt(2) * rho * s1[i] * s2[j])
    }
  }
  return(s3)
}

BestOfSingle <- function(s1, s2, s3, F1, F2, K1, K2, mat){
  rho12 <- (s1^2 + 0.5*s2^2 - s3^2) / (sqrt(2) * s1 * s2)
  rho23 <- (0.5*s2^2 + s3^2 - s1^2) / (-sqrt(2) * s2 * s3)
  rho13 <- (2*s3^2 + 2*s1^2 - s2^2) / (4 * s3 * s1)

  K3 <- K1 / K2
  F3 <- F1 / F2
  
  d1p <- (log(F1/K1) + 0.5*10*s1^2) / (s1*sqrt(10))
  d2p <- (log(F2/K2) + 0.5*5*s2^2) / (s2*sqrt(5))
  d3p <- (log(F3/K3) + 0.5*10*s3^2) / (s3*sqrt(10))
  
  d1m <- d1p - s1 * sqrt(10)
  d2m <- d2p - s2 * sqrt(5)
  d3m <- d3p - s3 * sqrt(10)
  
  t1 <- (F1 / K1) * pbivnorm(d1p, d3p, rho13)
  t2 <- (F2 / K2) * pbivnorm(d2p, -d3m, -rho23)
  t3 <- pbivnorm(-d1m, -d2m, rho12)
  return(t1 + t2 + t3 - 1)
}

BestOfPrice <- function(s1, s2, F1, F2, mat, rho){
  n <- nrow(s1)
  m <- nrow(s2)
  s3 <- sigma3(s1, s2, rho)
  K1 <- s1[,1]
  K2 <- s2[,1]
  s1 <- s1[,2]
  s2 <- s2[,2]
  F3 <- F1 / F2
  output <- matrix(NA, n, m)
  for(i in 1:n){
    for(j in 1:m){
      output[i, j] <- BestOfSingle(s1[i], s2[j], s3[i,j], F1, F2, K1[i], K2[j], mat)
    }
  }
  return(output)
}

# Black-Schole price
BS <- function(x, K, sig, r, T){
  d1 <- ( log(x/K) + (r+0.5*sig^2)*T ) / (sig*sqrt(T))
  d2 <- d1 - sig * sqrt(T)
  price <- x * pnorm(d1) - K * exp(-r*T) * pnorm(d2)
  price
}

# Calculates implied vol
ImpVol <- function(val, x, K, r, T, initGuess){
  sig_old <- initGuess
  sig_new <- 0
  iterate <- TRUE
  counter <- 0
  while(iterate){
    d1 <- ( log(x/K) + (r+0.5*sig_old^2)*T ) / (sig_old*sqrt(T))
    vega <- x * dnorm(d1) * sqrt(T)
    sig_new = sig_old - (BS(x, K, sig_old, r, T) - val) / vega
    counter = counter + 1
    if(abs(sig_new - sig_old) < 10e-9){
      iterate = FALSE
    }
    if(counter >= 100){
      iterate = FALSE
      sig_new = NA
    }
    sig_old = sig_new
  }
  sig_new
}

ForwardDensity <- function(firstYear, secondYear, date, rho, h){
  if(is.na(rho)){
    return(matrix(1, 2, 2))
  }
  if(is.character(date)){
    date <- which(OptionList[[1]]$Date == date) 
  }
  i15Apr <- date
  
  # Getting cap strikes and floor strikes
  capStrikes <- as.numeric(colnames(CapList[[1]]))
  floStrikes <- as.numeric(colnames(FloList[[1]]))
  
  i <- firstYear
  
  k <- SWIL[i15Apr, i+1]/100
  x <- CapList[[i]][i15Apr, ][CapIndices(k)]
  y <- FloList[[i]][i15Apr,][FloorIndices(k)]
  n <- length(FloorIndices(k))
  if(n==0){y <- numeric()}
  
  # Put-Call parity
  newCap <- array(NA, n)
  for(j in 1:n){
    newCap[j] <- (y[j] / 10000 + (Bonds[i15Apr, i] * (1 + SWIL[i15Apr, i+1]/100)^i) - (1+floStrikes[j])^i * Bonds[i15Apr, i]) * 10000
  }
  testStrikes <- c(floStrikes[FloorIndices(k)], capStrikes[CapIndices(k)])
  combCap <- cbind(testStrikes, c(newCap, x))
  colnames(combCap) <- rownames(combCap) <- NULL
  combCap <- combCap[which(combCap[,2] != 0),]
  combCap <- combCap[!is.na(combCap[,2]), ]
  
  if(nrow(combCap) < 5){
    return(matrix(1, 2, 2))
  }
  
  combCap <- RemoveConvex(combCap)
  
  combCapVols <- array(NA, nrow(combCap))
  for(j in 1:nrow(combCap)){
    skip_to_next <- FALSE
    tryCatch(ImpVol(combCap[j, 2]/(Bonds[i15Apr, i]*10000),(1 + SWIL[i15Apr, i+1]/100)^i,
                    (1+combCap[j, 1])^i, 0,
                    i, 0.1), 
             error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    else{
      combCapVols[j] <- ImpVol(combCap[j, 2]/(Bonds[i15Apr, i]*10000),(1 + SWIL[i15Apr, i+1]/100)^i,
                               (1+combCap[j, 1])^i, 0,
                               i, 0.1)
    }
  }
  
  # Fitting Spline
  capMoneyness <- (combCap[,1] + 1)^i
  expCapVol <- exp(combCapVols^2)
  capMoneyness <- capMoneyness[!is.na(expCapVol)]
  expCapVol <- expCapVol[!is.na(expCapVol)]
  
  Kmin <- 0.90
  Kmax <- 1.10
  
  CapVolSpline_mness <- smooth.spline(capMoneyness, expCapVol, spar = 0.5)
  smoothCapVolSpline_mness <- predict(CapVolSpline_mness, seq(Kmin, Kmax, h))
  
  # Calculating density
  K <- smoothCapVolSpline_mness$x
  sigma_tilde <- smoothCapVolSpline_mness$y
  fpart_tilde <- predict(CapVolSpline_mness, seq(Kmin, Kmax, h), deriv = 1)$y
  spart_tilde <- predict(CapVolSpline_mness, seq(Kmin, Kmax, h), deriv = 2)$y
  predPDF <- predCDF <- array(NA, length(K))
  for(j in 1:length(fpart_tilde)){
    predPDF[j] <- convexConditionTransformed(K[j], sigma_tilde[j], fpart_tilde[j], spart_tilde[j], i, (1+SWIL[i15Apr, i+1]/100)^i)
  }
  for(j in 1:length(fpart_tilde)){
    predCDF[j] <- 1 + CDFfromVol(K[j], sigma_tilde[j], fpart_tilde[j], i, (1+SWIL[i15Apr, i+1]/100)^i)
  }
  cdf5.new <- cbind(K, predCDF)
  pdf5.new <- cbind(K, predPDF)
  
  # Now 10y spline
  i <- secondYear
  
  k <- SWIL[i15Apr, i+1]/100
  x <- CapList[[i]][i15Apr, ][CapIndices(k)]
  y <- FloList[[i]][i15Apr,][FloorIndices(k)]
  n <- length(FloorIndices(k))
  if(n==0){y <- numeric()}
  
  # Put-Call parity
  newCap <- array(NA, n)
  for(j in 1:n){
    newCap[j] <- (y[j] / 10000 + (Bonds[i15Apr, i] * (1 + SWIL[i15Apr, i+1]/100)^i) - (1+floStrikes[j])^i * Bonds[i15Apr, i]) * 10000
  }
  testStrikes <- c(floStrikes[FloorIndices(k)], capStrikes[CapIndices(k)])
  combCap <- cbind(testStrikes, c(newCap, x))
  colnames(combCap) <- rownames(combCap) <- NULL
  combCap <- combCap[which(combCap[,2] != 0),]
  combCap <- combCap[!is.na(combCap[,2]), ]
  
  if(nrow(combCap) < 5){
    return(matrix(1, 2, 2))
  }
  
  combCap <- RemoveConvex(combCap)
  
  combCapVols <- array(NA, nrow(combCap))
  for(j in 1:nrow(combCap)){
    skip_to_next <- FALSE
    tryCatch(ImpVol(combCap[j, 2]/(Bonds[i15Apr, i]*10000),(1 + SWIL[i15Apr, i+1]/100)^i,
                    (1+combCap[j, 1])^i, 0,
                    i, 0.1), 
             error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    else{
      combCapVols[j] <- ImpVol(combCap[j, 2]/(Bonds[i15Apr, i]*10000),(1 + SWIL[i15Apr, i+1]/100)^i,
                               (1+combCap[j, 1])^i, 0,
                               i, 0.1)
    }
  }
  
  
  # Fitting Spline
  capMoneyness <- (combCap[,1] + 1)^i
  expCapVol <- exp(combCapVols^2)
  capMoneyness <- capMoneyness[!is.na(expCapVol)]
  expCapVol <- expCapVol[!is.na(expCapVol)]
  
  CapVolSpline_mness <- smooth.spline(capMoneyness, expCapVol, spar = 0.5)
  
  z.grid <- seq(Kmin, Kmax, h)
  int.area <- array(NA, length(z.grid))
  k = 1
  for(z in z.grid){
    y.grid <- seq(Kmin, Kmax, h)
    x.grid <- z * y.grid
    
    
    smoothCapVolSpline_mness <- predict(CapVolSpline_mness, x.grid)
    
    K <- smoothCapVolSpline_mness$x
    sigma_tilde <- smoothCapVolSpline_mness$y
    fpart_tilde <- predict(CapVolSpline_mness, x.grid, deriv = 1)$y
    spart_tilde <- predict(CapVolSpline_mness, x.grid, deriv = 2)$y
    predPDF <- predCDF <- array(NA, length(K))
    for(j in 1:length(fpart_tilde)){
      predPDF[j] <- convexConditionTransformed(K[j], sigma_tilde[j], fpart_tilde[j], spart_tilde[j], i, (1+SWIL[i15Apr, i+1]/100)^i)
    }
    for(j in 1:length(fpart_tilde)){
      predCDF[j] <- 1 + CDFfromVol(K[j], sigma_tilde[j], fpart_tilde[j], i, (1+SWIL[i15Apr, i+1]/100)^i)
    }
    new.pdf <- cbind(K, predPDF)
    #plot(new.pdf)
    new.cdf <- cbind(K, predCDF)
    dens <- array(NA, length(y.grid))
    for(j in 1:length(y.grid)){
      dens[j] <- JointDensity(new.cdf[j, 2], cdf5.new[j, 2], rho, pdf5.new[j, 2], new.pdf[j, 2])
    }
    dens[is.nan(dens)] <- 0
    int.area[k] <- TrapArea(y.grid, abs(y.grid) * dens)
    #print(int.area[k])
    k = k + 1
  }
  #plot(z.grid, int.area, type = "l", ylim = c(0,9))
  #lines(pdf5.new, col = "red")
  oneYearPDF <- predPDF <- cbind(z.grid, int.area)
  oneYearPDF[,1] <- (predPDF[,1])^(1/firstYear) - 1
  oneYearPDF[,2] <- predPDF[,2] * firstYear * (predPDF[,1])^((firstYear-1)/firstYear)
  return(oneYearPDF)
}












