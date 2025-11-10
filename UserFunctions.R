library(RQuantLib)
library(VineCopula)
library(copula)

# Computes derived cap prices from floor prices
DerivedCapPrices <- function(cap_prices, floor_prices, cap_strikes, floor_strikes,  k, bond_price, maturity, zone='ea', only_oom=FALSE){
  n <- length(floor_prices)
  if(n == 0){floor_prices <- numeric()}
  derived_caps <- array(NA, n)
  for(j in 1:n){
    derived_caps[j] <- (floor_prices[j] / 10000 + (bond_price * (1 + k)^maturity) - (1+floor_strikes[j])^maturity * bond_price) * 10000
  }
  all_strikes = sort(union(cap_strikes, floor_strikes))
  
  
  all_prices = array(NA, length(all_strikes))
  for (i in 1:length(all_strikes)){
    strike = all_strikes[i]
    # get cap and floor price
    if (is.element(strike, cap_strikes)){
      c_price = cap_prices[which(cap_strikes == strike)]
    } else {
      c_price = NA
    }
    if (is.element(strike, floor_strikes)){
      f_price = derived_caps[which(floor_strikes == strike)]
    } else {
      f_price = NA
    }
    # if both prices available: prefer the OOM price
    #change order of ifs
    if(strike < k){
      all_prices[i] = f_price
      if(!only_oom){
        if (is.na(f_price)){
          all_prices[i] = c_price
        }
      }
    } else {
      all_prices[i] = c_price
      if(!only_oom){
        if (is.na(c_price)){
          all_prices[i] = f_price
        }
      }
    }
  }
  cc = cbind(all_strikes, all_prices)
  cc <- cc[which(cc[,2] > 0), , drop = FALSE]
  cc <- cc[!is.na(cc[,2]), , drop = FALSE]
  if(nrow(cc) < 5){
    return(cc)
  }
  cc = RemoveConvex(cc)
  return(cc)
}



# Returns list of two densities from cap prices - one for total inflation, one for inflation rate
DensityFromCaps <- function(capPrices, capStrikes, swapRate, bondPrice, maturity, 
                            Kmin, Kmax, h, smoothParameter){
  stopifnot(length(capPrices) == length(capStrikes))
  n <- length(capPrices)
  impVol <- array(NA, n)  # Array to store implied volatilities
  capPrices <- capPrices / bondPrice
  # Computing implied volatilities
  for(j in 1:n){
    skip_to_next <- FALSE
    tryCatch(EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                                             (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                                             maturity, 0.1), 
             error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    impVol[j] <- EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                        (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                        maturity, 0.1)
  }
  # Defining pairs (K, \tilde{sigma})
  K <- (1 + capStrikes)^maturity
  tImpVol <- exp(impVol^2)
  K <- K[!is.na(impVol)]
  tImpVol <- tImpVol[!is.na(impVol)]
  # Copmute spline coefficients
  mSpline <- smooth.spline(K, tImpVol, spar = smoothParameter)
  # Spline evaluation acorss grid (with derivatives)
  mSmile <- predict(mSpline, seq(Kmin, Kmax, h))
  predK <- mSmile$x
  if(any(mSmile$y < 1)){
    predPDF <- array(NA, length(predK))
    predPDF <- cbind(predK, predPDF)
    oneYearPDF <- predPDF
    oneYearPDF[,1] <- (predPDF[,1])^(1/(maturity)) - 1
    return(list(predPDF, oneYearPDF))
  }
  predK <- mSmile$x
  sigma_tilde <- mSmile$y
  fpart_tilde <- predict(mSpline, seq(Kmin, Kmax, h), deriv = 1)$y
  spart_tilde <- predict(mSpline, seq(Kmin, Kmax, h), deriv = 2)$y
  # Copmuting PDF using DensityFromSpline function
  predPDF <- array(NA, length(predK))
  for(j in 1:length(predK)){
    predPDF[j] <- DensityFromSpline(predK[j], sigma_tilde[j], fpart_tilde[j], 
                                    spart_tilde[j], maturity, (1+swapRate)^maturity)
  }
  # Returns (x,y) points of density
  predPDF <- cbind(predK, predPDF)
  oneYearPDF <- predPDF
  oneYearPDF[,1] <- (predPDF[,1])^(1/(maturity)) - 1
  oneYearPDF[,2] <- predPDF[,2] * (maturity) * (predPDF[,1])^(((maturity)-1)/(maturity))
  return(list(predPDF, oneYearPDF))
}

# Returns density function from spline + derivatives
DensityFromSpline <- function(K, v, fPart, sPart, tau, F_price){
  v_imp <- sqrt(log(v))
  d1 <- (log(F_price/K) + 0.5*v_imp^2 * tau) / (v_imp * sqrt(tau))
  d2 <- d1 - v_imp * sqrt(tau)
  
  x1 <- dnorm(d2) / (K * sqrt(log(v)) * sqrt(tau))
  x2 <- (d1 * dnorm(d2) * fPart) / (v * log(v))
  x3 <- (K * dnorm(d2) * sqrt(tau) * (d1 * d2 - 2*log(v) - 1) * fPart^2) / (4 * v^2 * (log(v))^1.5)
  x4 <- K * dnorm(d2) * sqrt(tau) * sPart / (2 * v * sqrt(log(v)))
  
  return(x1 + x2 + x3 + x4)
}

# Returns density of forward inflation rate over [T1, T2]
DensityForward <- function(splineT2, pdfT1, cdfT1, xgrid, t1grid, T1, T2, rho, 
                           swapRateT2){
  int.area <- t2grid <- array(NA, length(xgrid))
  k = 1 # counter
  for(x in xgrid){
    t2grid <- x * t1grid
    predSpline <- predict(splineT2, t2grid)
    
    # Evaluating Spline at new grid
    K <- predSpline$x
    sigma_tilde <- predSpline$y
    fpart_tilde <- predict(splineT2, t2grid, deriv = 1)$y
    spart_tilde <- predict(splineT2, t2grid, deriv = 2)$y
    # computing pdf and cdf at new grid
    predPDF <- predCDF <- array(NA, length(K))
    for(j in 1:length(fpart_tilde)){
      predPDF[j] <- DensityFromSpline(K[j], sigma_tilde[j], fpart_tilde[j], 
                                      spart_tilde[j], T2, (1+swapRateT2)^T2)
    }
    for(j in 1:length(fpart_tilde)){
      predCDF[j] <- 1 + CDFfromVol(K[j], sigma_tilde[j], fpart_tilde[j], T2, 
                                   (1+swapRateT2)^T2)
    }
    new.pdf <- cbind(K, predPDF)
    new.cdf <- cbind(K, predCDF)
    # Computing joint density values
    dens <- array(NA, length(t1grid))
    for(j in 1:length(t1grid)){
      dens[j] <- JointDensity(new.cdf[j, 2], cdfT1[j, 2], rho, pdfT1[j, 2], 
                              new.pdf[j, 2])
    }
    dens[is.nan(dens)] <- 0
    # Integrating joint density
    int.area[k] <- TrapArea(t1grid, abs(t1grid) * dens)
    k = k + 1 # counter
  }
  # Transofrming into a one year pdf
  oneYearPDF <- predPDF <- cbind(xgrid, int.area)
  oneYearPDF[,1] <- (predPDF[,1])^(1/(T2-T1)) - 1
  oneYearPDF[,2] <- predPDF[,2] * (T2-T1) * (predPDF[,1])^(((T2-T1)-1)/(T2-T1))
  return(oneYearPDF)
}

# Returns spline from cap prices
GetSpline <- function(capPrices, capStrikes, swapRate, bondPrice, maturity, smoothParameter){
  stopifnot(length(capPrices) == length(capStrikes))
  n <- length(capPrices)
  impVol <- array(NA, n)  # Array to store implied volatilities
  capPrices <- capPrices / bondPrice
  # Computing implied volatilities
  for(j in 1:n){
    skip_to_next = FALSE
    tryCatch({
      impVol[j] <- EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                                                   (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                                                   maturity, 0.1)}, error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    
  }
  # Defining pairs (K, \tilde{sigma})
  K <- (1 + capStrikes)^maturity
  tImpVol <- exp(impVol^2)
  K <- K[!is.na(impVol)]
  tImpVol <- tImpVol[!is.na(impVol)]
  # Copmute spline coefficients
  mSpline <- smooth.spline(K, tImpVol, spar = smoothParameter)
  return(mSpline)
}

# Returns the CDF of total inflation from cap prices
CDFfromCaps <- function(capPrices, capStrikes, swapRate, bondPrice, maturity, 
                        Kmin, Kmax, h, smoothParameter){
  stopifnot(length(capPrices) == length(capStrikes))
  n <- length(capPrices)
  impVol <- array(NA, n)  # Array to store implied volatilities
  capPrices <- capPrices / bondPrice
  # Computing implied volatilities
  for(j in 1:n){
    skip_to_next <- FALSE
    tryCatch(EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                                             (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                                             maturity, 0.1), error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    impVol[j] <- EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                                                 (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                                                 maturity, 0.1)
  }
  # Defining pairs (K, \tilde{sigma})
  K <- (1 + capStrikes)^maturity
  tImpVol <- exp(impVol^2)
  K <- K[!is.na(impVol)]
  tImpVol <- tImpVol[!is.na(impVol)]
  # Copmute spline coefficients
  mSpline <- smooth.spline(K, tImpVol, spar = smoothParameter)
  # Spline evaluation acorss grid (with derivatives)
  mSmile <- predict(mSpline, seq(Kmin, Kmax, h))
  predK <- mSmile$x
  sigma_tilde <- mSmile$y
  fpart_tilde <- predict(mSpline, seq(Kmin, Kmax, h), deriv = 1)$y
  spart_tilde <- predict(mSpline, seq(Kmin, Kmax, h), deriv = 2)$y
  # Copmuting PDF using DensityFromSpline function
  predCDF <- array(NA, length(predK))
  for(j in 1:length(predK)){
    predCDF[j] <- CDFfromVol(predK[j], sigma_tilde[j], fpart_tilde[j], maturity, (1+swapRate)^maturity)
  }
  predCDF = predCDF + 1
  return(cbind(predK, predCDF))
}


# Forward density using t-copula
tCopulaDensityForward <- function(splineT2, pdfT1, cdfT1, xgrid, t1grid, T1, T2, rho, v, 
                           swapRateT2){
  int.area <- t2grid <- array(NA, length(xgrid))
  k = 1 # counter
  for(x in xgrid){
    t2grid <- x * t1grid
    predSpline <- predict(splineT2, t2grid)
    
    # Evaluating Spline at new grid
    K <- predSpline$x
    sigma_tilde <- predSpline$y
    fpart_tilde <- predict(splineT2, t2grid, deriv = 1)$y
    spart_tilde <- predict(splineT2, t2grid, deriv = 2)$y
    # computing pdf and cdf at new grid
    predPDF <- predCDF <- array(NA, length(K))
    for(j in 1:length(fpart_tilde)){
      predPDF[j] <- DensityFromSpline(K[j], sigma_tilde[j], fpart_tilde[j], 
                                      spart_tilde[j], T2, (1+swapRateT2)^T2)
    }
    for(j in 1:length(fpart_tilde)){
      predCDF[j] <- 1 + CDFfromVol(K[j], sigma_tilde[j], fpart_tilde[j], T2, 
                                   (1+swapRateT2)^T2)
    }
    new.pdf <- cbind(K, predPDF)
    new.cdf <- cbind(K, predCDF)
    # Computing joint density values
    dens <- array(NA, length(t1grid))
    for(j in 1:length(t1grid)){
      dens[j] <- tCopulaJointDensity(new.cdf[j, 2], cdfT1[j, 2], rho, v, pdfT1[j, 2], 
                              new.pdf[j, 2])
    }
    dens[is.nan(dens)] <- 0
    # Integrating joint density
    int.area[k] <- TrapArea(t1grid, abs(t1grid) * dens)
    k = k + 1 # counter
  }
  # Transofrming into a one year pdf
  oneYearPDF <- predPDF <- cbind(xgrid, int.area)
  oneYearPDF[,1] <- (predPDF[,1])^(1/(T2-T1)) - 1
  oneYearPDF[,2] <- predPDF[,2] * (T2-T1) * (predPDF[,1])^(((T2-T1)-1)/(T2-T1))
  return(oneYearPDF)
}


# Forward density using t-copula
GtCopulaDensityForward <- function(splineT2, pdfT1, cdfT1, xgrid, t1grid, T1, T2, rho, v1, v2, 
                                  swapRateT2){
  int.area <- t2grid <- array(NA, length(xgrid))
  k = 1 # counter
  for(x in xgrid){
    t2grid <- x * t1grid
    predSpline <- predict(splineT2, t2grid)
    
    # Evaluating Spline at new grid
    K <- predSpline$x
    sigma_tilde <- predSpline$y
    fpart_tilde <- predict(splineT2, t2grid, deriv = 1)$y
    spart_tilde <- predict(splineT2, t2grid, deriv = 2)$y
    # computing pdf and cdf at new grid
    predPDF <- predCDF <- array(NA, length(K))
    for(j in 1:length(fpart_tilde)){
      predPDF[j] <- DensityFromSpline(K[j], sigma_tilde[j], fpart_tilde[j], 
                                      spart_tilde[j], T2, (1+swapRateT2)^T2)
    }
    for(j in 1:length(fpart_tilde)){
      predCDF[j] <- 1 + CDFfromVol(K[j], sigma_tilde[j], fpart_tilde[j], T2, 
                                   (1+swapRateT2)^T2)
    }
    new.pdf <- cbind(K, predPDF)
    new.cdf <- cbind(K, predCDF)
    # Computing joint density values
    dens <- array(NA, length(t1grid))
    for(j in 1:length(t1grid)){
      dens[j] <- gtCopulaJointDensity2(new.cdf[j, 2], cdfT1[j, 2], rho, v1, v2, pdfT1[j, 2], 
                                     new.pdf[j, 2])
    }
    dens[is.nan(dens)] <- 0
    # Integrating joint density
    int.area[k] <- TrapArea(t1grid, abs(t1grid) * dens)
    k = k + 1 # counter
  }
  # Transofrming into a one year pdf
  oneYearPDF <- predPDF <- cbind(xgrid, int.area)
  oneYearPDF[,1] <- (predPDF[,1])^(1/(T2-T1)) - 1
  oneYearPDF[,2] <- predPDF[,2] * (T2-T1) * (predPDF[,1])^(((T2-T1)-1)/(T2-T1))
  return(oneYearPDF)
}


ProbMomentsDF <- function(Year, Kmin, Kmax, h, n, zone='ea', bins='old'){
  i <- Year
  capStrikes <- as.numeric(colnames(newCapList[[Year]])) # the strikes for our caps
  floStrikes <- as.numeric(colnames(newFloList[[Year]])) # the strikes for our floors
  capPrices <- newCapList[[i]][200, ] # cap prices
  floPrices <- newFloList[[i]][200, ] # floor prices
  kswap <- newSWIL[200, i+1] / 100 # the swap rate
  bondPrice <- newBonds[200, i] # the bond price
  combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
  x.dens <- DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[2]][,1]
  newDensMat1Y <- matrix(NA, n, length(x.dens))
  for(j in 1:n){
    #change back
    #if(j != 400){next}
    capStrikes <- as.numeric(colnames(newCapList[[Year]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(newFloList[[Year]])) # the strikes for our floors
    capPrices <- newCapList[[i]][j, ] # cap prices
    floPrices <- newFloList[[i]][j, ] # floor prices
    kswap <- newSWIL[j, i+1] / 100 # the swap rate
    bondPrice <- newBonds[j, i] # the bond price
    skip_to_next <- FALSE
    tryCatch(DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone), 
             error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){
      print(paste('Error: ', 'j'))
      next
    }
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone = zone)
    if(is.integer(combCap)){
      print(j)
      next
    }
    skip_to_next <- FALSE
    tryCatch(DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[2]][,2], 
             error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){
      print(paste('Error: ', 'j'))
      next
    }
    #print(combCap)
    out <- DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[2]]
    h1 <- out[, 2]
    x_dens = out[, 1]
    #print(h1)
    if(length(h1) < 200){
      #next
    }
    newDensMat1Y[j,] <- h1
    
    if(j%%10 == 0){
      cat(paste(j, ", ", sep = ""))
    }
  }
  
  #plot(x.dens, newDensMat1Y[2870,])
  
  ## Moments from matrix
  if (bins == 'old'){
    EV <- array(NA, n)
    V <- array(NA, n)
    pi0 <- array(NA, n)
    pi2 <- array(NA, n)
    pi3 <- array(NA, n)
    pi15 <- array(NA, n)
    pi015 <- array(NA, n)
    pi152 <- array(NA, n)
    pi23 <- array(NA, n)
    skew <- array(NA, n)
    kurt <- array(NA, n)
    for(i in 1:n){
      x <- x.dens[!is.na(newDensMat1Y[i, ])]
      y <- newDensMat1Y[i, ][!is.na(newDensMat1Y[i, ])]
      if(length(x) > 10){
        EV[i] <- mu <-  TrapArea(x, x * y)
        
        V[i] <- sig2 <- TrapArea(x, x^2 * y) - mu^2
        pi0[i] <- TrapArea(x[x < 0], y[x < 0])
        pi2[i] <- TrapArea(x[x < 0.02], y[x < 0.02])
        pi3[i] <- TrapArea(x[x < 0.03], y[x < 0.03])
        pi15[i] <- TrapArea(x[x < 0.015], y[x < 0.015])
        pi015[i] <- pi15[i] - pi0[i]
        pi152[i] <- pi2[i] - pi15[i]
        pi23[i] <- pi3[i] - pi2[i]
        skew[i] <- (TrapArea(x, x^3 * y) - 3 * mu * sig2 - mu^3) / sig2^(3/2)
        kurt[i] <- TrapArea(x, x^4 * y) / sig2^2
      }
    }
    covid_prob_complete1y <- data.frame(Date = newOptionList[[Year]]$Date[1:n], pi0, pi015, pi152, pi23, 1-pi3)
    colnames(covid_prob_complete1y) <- c("Date","pi.0", "0.pi.15", "15.pi.2", "2.pi.3", "pi.3")
  }
  
  if (bins == 'new'){
    EV <- array(NA, n)
    V <- array(NA, n)
    skew <- array(NA, n)
    kurt <- array(NA, n)
    
    pim1 <- array(NA, n)
    pi0 <- array(NA, n)
    pi15 <- array(NA, n)
    pi2 <- array(NA, n)
    pi3 <- array(NA, n)
    pi4 <- array(NA, n)
    pi5 <- array(NA, n)
    
    
    pim10 <- array(NA, n)
    pi015 <- array(NA, n)
    pi152 <- array(NA, n)
    pi23 <- array(NA, n)
    pi34 <- array(NA, n)
    pi45 <- array(NA, n)
    
    for(i in 1:n){
      x <- x.dens[!is.na(newDensMat1Y[i, ])]
      y <- newDensMat1Y[i, ][!is.na(newDensMat1Y[i, ])]
      if(length(x) > 10){
        EV[i] <- mu <-  TrapArea(x, x * y)
        V[i] <- sig2 <- TrapArea(x, x^2 * y) - mu^2
        skew[i] <- (TrapArea(x, x^3 * y) - 3 * mu * sig2 - mu^3) / sig2^(3/2)
        kurt[i] <- TrapArea(x, x^4 * y) / sig2^2
        
        pim1[i] <- TrapArea(x[x < -0.01], y[x < -0.01])
        pi0[i] <- TrapArea(x[x < 0], y[x < 0])
        pi2[i] <- TrapArea(x[x < 0.02], y[x < 0.02])
        pi15[i] <- TrapArea(x[x < 0.015], y[x < 0.015])
        pi3[i] <- TrapArea(x[x < 0.03], y[x < 0.03])
        pi4[i] <- TrapArea(x[x < 0.04], y[x < 0.04])
        pi5[i] <- TrapArea(x[x < 0.05], y[x < 0.05])
        
        pim10[i] <- pi0[i] - pim1[i]
        pi015[i] <- pi15[i] - pi0[i]
        pi152[i] <- pi2[i] - pi15[i]
        pi23[i] <- pi3[i] - pi2[i]
        pi34[i] <- pi4[i] - pi3[i]
        pi45[i] <- pi5[i] - pi4[i]
        
      }
    }
    covid_prob_complete1y <- data.frame(Date = newOptionList[[Year]]$Date[1:n], pim1, pim10, pi015, pi152, pi23, pi34, pi45, 1-pi5)
    colnames(covid_prob_complete1y) <- c("Date", "pi.-1", "-1.pi.0", "0.pi.15", "15.pi.2", "2.pi.3", "3.pi.4", "4.pi.5", "5.pi")
  }
  
  covid_moments_complete1y <- data.frame(newOptionList[[Year]]$Date[1:n], EV, V, skew, kurt)
  colnames(covid_moments_complete1y) <- c("Date", "Mean", "Variance", "Skewness", "Kurtosis")
  
  #plot(covid_moments_complete1y$Date, covid_moments_complete1y$Mean, type = "l")
  
  
  
  return(list(covid_moments_complete1y, covid_prob_complete1y, newDensMat1Y, x_dens))
}


NumOfNAs <- function(df){
  return(apply(is.na(df), 1, sum))
}

GetTCopulaParams <- function(dnI5, dnI10, window = 100, rm.NA = FALSE){
  n <- length(dnI5)
  w <- window
  new.params <- matrix(NA, n, 2)
  for(i in (w+1):n){
    set.seed(123)
    mTCop <- tCopula(dim = 2)
    uv <- pobs(cbind(dnI5[(i-w):(i-1)], dnI10[(i-w):(i-1)]))
    skip_to_next <- FALSE
    tryCatch(mFit <- fitCopula(mTCop, uv, method = "ml"), error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    mFit <- fitCopula(mTCop, uv, method = "ml")
    new.params[i, ] <- coef(mFit)
    cat(paste(i, ", "))
  }
  if(rm.NA){
    new.params <- new.params[-c(1:w), ]
  }
  return(new.params)
}

GetGParams <- function(dnI5, dnI10, window = 100, rm.NA = FALSE){
  n <- length(dnI5)
  w <- window
  new.params <- matrix(NA, n, 1)
  for(i in (w+1):n){
    set.seed(123)
    mTCop <- normalCopula(dim = 2)
    uv <- pobs(cbind(dnI5[(i-w):(i-1)], dnI10[(i-w):(i-1)]))
    skip_to_next <- FALSE
    tryCatch(mFit <- fitCopula(mTCop, uv, method = "ml"), error=function(e){skip_to_next <<- TRUE})
    if(skip_to_next){next}
    mFit <- fitCopula(mTCop, uv, method = "ml")
    new.params[i] <- coef(mFit)
    cat(paste(i, ", "))
  }
  if(rm.NA){
    new.params <- new.params[-c(1:w), ]
  }
  return(new.params)
}


SwapRateReturns <- function(I5, mat){
  nI5 <- (1 + I5 / 100)^mat
  dnI5 <- diff(nI5)
  return(dnI5)
}

get_params <- function(first_swil, window_size, horizon='5y5y', method='t', n_start=1){
  stopifnot(nrow(first_swil) >= window_size + 2)
  first_n = tail(first_swil, window_size + 2)
  SWIL = rbind.data.frame(first_n, newSWIL[, c(1, 2, 3, 6, 11)])
  
  if (horizon == '5y5y'){
    one <- SwapRateReturns(SWIL$X5, 5)
    two <- SwapRateReturns(SWIL$X10, 10)
  } else if (horizon == '1y1y'){
    one <- SwapRateReturns(SWIL$X1, 1)
    two <- SwapRateReturns(SWIL$X2, 2)
  }
  
  SWIL_returns <- cbind.data.frame(SWIL$Date[-1], one, two)[-c(1,2),]
  colnames(SWIL_returns)[1] = 'Date'
  if (method == 't'){
    t_params <- matrix(NA, nrow(SWIL_returns), 2)
    one <- SWIL_returns$one
    two <- SWIL_returns$two
    for(i in n_start:(nrow(SWIL) - window_size+1)){
      skip_to_next = FALSE
      window_one <- one[i:(window_size+i-1)]
      window_two <- two[i:(window_size+i-1)]
      
      x <- cbind(window_one, window_two)
      u <- pobs(x)
      tryCatch({
        cop <- fitCopula(tCopula(dim=2, dispstr="un"), u, method="ml")
        t_params[i + window_size-1, 1] = cop@copula@parameters[1]
        t_params[i + window_size-1, 2] = cop@copula@parameters[2]
      }, error = function(e) { skip_to_next <<- TRUE})
      if (skip_to_next){next}
      
      if(!(i %% 50)){
        print(i)
      }
    }
    t_copula_params <- cbind.data.frame(SWIL_returns$Date, t_params)
    new_params <- t_copula_params[-(1:(window_size-1)), c(2, 3)]
  }
  if (method == 'gt'){
    library(nvmix)
    gt_params <- matrix(NA, nrow(SWIL_returns), 3)
    one <- SWIL_returns$one
    two <- SWIL_returns$two
    for(i in n_start:(nrow(SWIL) - window_size+1)){
      skip_to_next = FALSE
      window_one <- one[i:(window_size+i-1)]
      window_two <- two[i:(window_size+i-1)]
      
      x <- cbind(window_one, window_two)
      u <- pobs(x)
      tryCatch(
        {
          x1 = fitgStudentcopula(x, groupings = c(1,2))
          gt_params[i + window_size - 1, 1] <- x1$scale[1,2]
          gt_params[i + window_size - 1, 2:3] <- x1$df
        }, error = function(e){skip_to_next <<- TRUE}
      )
      #print(gt_params[i + window_size - 1,])
      if (skip_to_next){next}
      
      if(!(i %% 50)){
        print(i)
      }
    }
    gt_copula_params <- cbind.data.frame(SWIL_returns$Date, gt_params)
    new_params <- gt_copula_params[-(1:(window_size-1)), c(2, 3, 4)]
    
  }
  
  if (method == 'gauss'){
    params <- matrix(NA, nrow(SWIL_returns), 1)
    one <- SWIL_returns$one
    two <- SWIL_returns$two
    for(i in n_start:(nrow(SWIL) - window_size+1)){
      skip_to_next = FALSE
      window_one <- one[i:(window_size+i-1)]
      window_two <- two[i:(window_size+i-1)]
      
      x <- cbind(window_one, window_two)
      u <- pobs(x)
      mTCop <- normalCopula(dim = 2)
      tryCatch(mFit <- fitCopula(mTCop, u, method = "ml"), error=function(e){skip_to_next <<- TRUE})
      if (skip_to_next){next}
      params[i + window_size - 1] = coef(mFit)
      if(!(i %% 50)){
        print(i)
      }
    }
    copula_params <- cbind.data.frame(SWIL_returns$Date, params)
    new_params <- copula_params[-(1:(window_size-1)), 2]
  }
  
  return (new_params)
}

AllForwardDensities <- function(T1, T2, params, n, method = "Gauss", Kmin, Kmax, h, CapList = newCapList, FloList = newFloList, 
                                SWIL = newSWIL, Bonds = newBonds, OptionList = newOptionList, zone='ea'){
  m <- length(seq(Kmin, Kmax, h))
  densMat <- matrix(NA, n, m)
  for(j in 1:n){
    if(sum(is.na(params[j, ])) > 0){
      next
    }
    date_indx = j
    i <- T1
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    
    # pdf and cdf for 5 year inflation
    cdf5Y <- CDFfromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)
    if(is.null(cdf5Y)){next}
    pdf5Y <- DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[1]]
    
    i <- T2
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    # Spline for 10 year inflation
    skip_to_next = FALSE
    tryCatch(spline10year <- GetSpline(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, 0.5), 
             error=function(e){skip_to_next <<- TRUE})
    if (skip_to_next){next}
    
    # Computes the forward density (5y5y in this case), uses rho = 0.5 (example).
    if(method == "t"){
      rho = params[j, 1]
      v = params[j, 2]
      if(!is.na(rho)){
        tdensity5y5y <- tCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                              T2, rho = rho, v = v, kswap)
        densMat[j, ] <- tdensity5y5y[,2]
      }
    }
    
    if(method == "Gauss"){
      rho = params[j]
      if(!is.na(rho)){
        density5y5y <- DensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                      T2, rho = rho, kswap)
        densMat[j, ] <- density5y5y[,2]
      }
    }
    
    if(method == "gt"){
      rho = params[j, 1]
      v1 = params[j, 2]
      v2 = params[j, 3]
      if(!is.na(rho)){
        density5y5y <- GtCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                      T2, rho = rho, v1=v1, v2=v2, kswap)
        densMat[j, ] <- density5y5y[,2]
      }
    }
    
    cat(paste(j, ", ", sep = ""))
  }
  x.dens <- DensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                           T2, 0.5, kswap)[,1]
  return(list(x.dens, densMat))
}


ComparePlot <- function(GDensList55, TDensList55, indx){
  yg <- GDensList55[[2]][indx, ]
  yt <- TDensList55[[2]][indx, ]
  x <- TDensList55[[1]]
  y.max <- max(max(yg), max(yt))
  
  plot(x, yg, ylim = c(0, y.max+2), type = "l", lwd = 2.5, col = 2)
  abline(v = 0)
  abline(h = 0)
  lines(x, yt, col = "blue", lwd = 2.5)
}


GetMomentsAndProbs <- function(densList, n, bins='old'){
  x.dens <- densList[[1]]
  newDensMat1Y <- densList[[2]]
  ## Moments from matrix
  if (bins =='old'){
    EV <- array(NA, n)
    V <- array(NA, n)
    pi0 <- array(NA, n)
    pi2 <- array(NA, n)
    pi3 <- array(NA, n)
    pi15 <- array(NA, n)
    pi015 <- array(NA, n)
    pi152 <- array(NA, n)
    pi23 <- array(NA, n)
    skew <- array(NA, n)
    kurt <- array(NA, n)
    for(i in 1:n){
      if(sum(is.na(newDensMat1Y[i, ])) > 20){next}
      if(sum(newDensMat1Y[i, ] == 0) > 20){next}
      x <- x.dens[!is.na(newDensMat1Y[i, ])]
      y <- newDensMat1Y[i, ][!is.na(newDensMat1Y[i, ])]
      
      if(length(x) > length(x.dens)-3){
        EV[i] <- mu <-  TrapArea(x, x * y)
        
        V[i] <- sig2 <- TrapArea(x, x^2 * y) - mu^2
        pi0[i] <- TrapArea(x[x < 0], y[x < 0])
        pi2[i] <- TrapArea(x[x < 0.02], y[x < 0.02])
        pi3[i] <- TrapArea(x[x < 0.03], y[x < 0.03])
        pi15[i] <- TrapArea(x[x < 0.015], y[x < 0.015])
        pi015[i] <- pi15[i] - pi0[i]
        pi152[i] <- pi2[i] - pi15[i]
        pi23[i] <- pi3[i] - pi2[i]
        skew[i] <- (TrapArea(x, x^3 * y) - 3 * mu * sig2 - mu^3) / sig2^(3/2)
        kurt[i] <- TrapArea(x, x^4 * y) / sig2^2
      }
    }
    covid_prob_complete1y <- data.frame(Date = newOptionList[[5]]$Date[1:n], pi0, pi015, pi152, pi23, 1-pi3)
    colnames(covid_prob_complete1y) <- c("Date","pi.0", "0.pi.15", "15.pi.2", "2.pi.3", "pi.3")
  }
  
  if (bins == 'new'){
    EV <- array(NA, n)
    V <- array(NA, n)
    skew <- array(NA, n)
    kurt <- array(NA, n)
    
    pim1 <- array(NA, n)
    pi0 <- array(NA, n)
    pi15 <- array(NA, n)
    pi2 <- array(NA, n)
    pi3 <- array(NA, n)
    pi4 <- array(NA, n)
    pi5 <- array(NA, n)
    
    
    pim10 <- array(NA, n)
    pi015 <- array(NA, n)
    pi152 <- array(NA, n)
    pi23 <- array(NA, n)
    pi34 <- array(NA, n)
    pi45 <- array(NA, n)
    for(i in 1:n){
      if(sum(is.na(newDensMat1Y[i, ])) > 20){next}
      if(sum(newDensMat1Y[i, ] == 0) > 20){next}
      x <- x.dens[!is.na(newDensMat1Y[i, ])]
      y <- newDensMat1Y[i, ][!is.na(newDensMat1Y[i, ])]
      
      if(length(x) > length(x.dens)-3){
        EV[i] <- mu <-  TrapArea(x, x * y)
        V[i] <- sig2 <- TrapArea(x, x^2 * y) - mu^2
        skew[i] <- (TrapArea(x, x^3 * y) - 3 * mu * sig2 - mu^3) / sig2^(3/2)
        kurt[i] <- TrapArea(x, x^4 * y) / sig2^2
        
        pim1[i] <- TrapArea(x[x < -0.01], y[x < -0.01])
        pi0[i] <- TrapArea(x[x < 0], y[x < 0])
        pi2[i] <- TrapArea(x[x < 0.02], y[x < 0.02])
        pi15[i] <- TrapArea(x[x < 0.015], y[x < 0.015])
        pi3[i] <- TrapArea(x[x < 0.03], y[x < 0.03])
        pi4[i] <- TrapArea(x[x < 0.04], y[x < 0.04])
        pi5[i] <- TrapArea(x[x < 0.05], y[x < 0.05])
        
        pim10[i] <- pi0[i] - pim1[i]
        pi015[i] <- pi15[i] - pi0[i]
        pi152[i] <- pi2[i] - pi15[i]
        pi23[i] <- pi3[i] - pi2[i]
        pi34[i] <- pi4[i] - pi3[i]
        pi45[i] <- pi5[i] - pi4[i]
      }
    }
    covid_prob_complete1y <- data.frame(Date = newOptionList[[1]]$Date[1:n], pim1, pim10, pi015, pi152, pi23, pi34, pi45, 1-pi5)
    colnames(covid_prob_complete1y) <- c("Date", "pi.-1", "-1.pi.0", "0.pi.15", "15.pi.2", "2.pi.3", "3.pi.4", "4.pi.5", "5.pi")
  }
  
  covid_moments_complete1y <- data.frame(newOptionList[[1]]$Date[1:n], EV, V, skew, kurt)
  colnames(covid_moments_complete1y) <- c("Date", "Mean", "Variance", "Skewness", "Kurtosis")
  
  #plot(covid_moments_complete1y$Date, covid_moments_complete1y$Mean, type = "l")
  
  
  
  return(list(covid_moments_complete1y, covid_prob_complete1y))
}

StackedAreaPlot <- function(df){
  library(ggplot2)
  prob.df55 <- df
  Probability <- ggplot2:::interleave(prob.df55[,6], prob.df55[,5], prob.df55[,4],prob.df55[,3], prob.df55[,2])
  nn <- length(Probability)
  Interval <- rep(c(">3%", "[2%, 3%]", "[1.5%, 2%]", "[0%, 1.5%]", "<0%"), times = (nn / 5))
  Date <- as.Date(rep(prob.df55$Date, each=5))
  
  dat <- data.frame(Date, Probability, Interval)
  dat$Interval <- factor(dat$Interval , levels=c(">3%", "[2%, 3%]", "[1.5%, 2%]", "[0%, 1.5%]", "<0%") )
  # stacked area chart
  test <- head(dat, 9)
  n1 <- ggplot(dat, aes(x=Date, y=Probability, fill=Interval)) + 
    geom_area() + scale_x_date(date_breaks = "1 year", date_labels = "%Y") + theme_classic()
  n1
}

MountainRangePlot <- function(densMat, x.dens, kmin, kmax, y.dens, xcoord, ycoord, zcoord, zoom){
  library(plotly)
  x.dens <- x.dens * 100
  y.dens <- y.dens[!is.na(densMat[,1])]
  densMat <- densMat[!is.na(densMat[,1]), ]
  x.dens.new <- x.dens[kmin:kmax]
  densMat.new <- densMat[, kmin:kmax]
  f2 <- plot_ly(x = x.dens.new, y = y.dens, z = densMat.new, showscale = FALSE) %>% add_surface(colorscale = list(c(0, 0.1, 0.7, 1), 
                                                                                                                  c("grey", "orange", "red", "darkred"))) %>% 
    layout(scene = list(aspectmode = "manual", aspectratio = list(x=0.8*zoom, y=(14*zoom)/15, z=zoom*0.4), 
                        xaxis = list(title = "Inflation rate (%)", autotick = FALSE,
                                     ticks = "outside",
                                     tick0 = -2,
                                     dtick = 1,
                                     ticklen = 5,
                                     tickwidth = 2,
                                     tickcolor = toRGB("blue")),
                        yaxis = list(title = "Date"),
                        zaxis = list(title = "Density"), camera = list(eye = list(x = xcoord, y = ycoord, z = zcoord))))
  f2
}

MomentsPlot <- function(df){
  US_10y_DF <- df
  par(mfrow = c(2,2))
  plot(US_10y_DF[[1]]$Date, US_10y_DF[[1]]$Mean, type = "l", xlab = "Date", ylab = "Mean")
  plot(US_10y_DF[[1]]$Date, US_10y_DF[[1]]$Variance, type = "l", xlab = "Date", ylab = "Variance")
  plot(US_10y_DF[[1]]$Date, US_10y_DF[[1]]$Skewness, type = "l", xlab = "Date", ylab = "Skewness")
  plot(US_10y_DF[[1]]$Date, US_10y_DF[[1]]$Kurtosis, type = "l", xlab = "Date", ylab = "Kurtosis")
}

CompareMoments <- function(df1, df2){
  par(mfrow = c(2,2))
  plot(df1[[1]]$Date, df1[[1]]$Mean, type = "l", xlab = "Date", ylab = "Mean")
  lines(df2[[1]]$Date, df2[[1]]$Mean, col = 2)
  plot(df1[[1]]$Date, df1[[1]]$Variance, type = "l", xlab = "Date", ylab = "Variance")
  lines(df2[[1]]$Date, df2[[1]]$Variance, col = 2)
  plot(df1[[1]]$Date, df1[[1]]$Skewness, type = "l", xlab = "Date", ylab = "Skewness")
  lines(df2[[1]]$Date, df2[[1]]$Skewness, col = 2)
  plot(df1[[1]]$Date, df1[[1]]$Kurtosis, type = "l", xlab = "Date", ylab = "Kurtosis")
  lines(df2[[1]]$Date, df2[[1]]$Kurtosis, col = 2)
}

CompareProbs <- function(df1, df2){
  par(mfrow = c(2,2))
  plot(df1[[2]]$Date, df1[[2]]$pi.0, type = "l", xlab = "Date", ylab = "Probability", main = "< 0%")
  lines(df2[[2]]$Date, df2[[2]]$pi.0, col = 2)
  plot(df1[[2]]$Date, df1[[2]]$`0.pi.15`, type = "l", xlab = "Date", ylab = "Probability", main = "[0%, 1.5%]")
  lines(df2[[2]]$Date, df2[[2]]$`0.pi.15`, col = 2)
  plot(df1[[2]]$Date, df1[[2]]$`0.pi.15`, type = "l", xlab = "Date", ylab = "Probability", main = "[1.5%, 2%]")
  lines(df2[[2]]$Date, df2[[2]]$`0.pi.15`, col = 2)
  plot(df1[[2]]$Date, df1[[2]]$pi.3, type = "l", xlab = "Date", ylab = "Probability", main = "> 3%")
  lines(df2[[2]]$Date, df2[[2]]$pi.3, col = 2)
}

AllForwardDensitiesSaving <- function(T1, T2, params, n_start, n_end, n, method = "Gauss", Kmin, Kmax, h, CapList = newCapList, FloList = newFloList, 
                                      SWIL = newSWIL, Bonds = newBonds, OptionList = newOptionList, zone='ea'){
  m <- length(seq(Kmin, Kmax, h))
  densMat <- matrix(NA, n, m)
  fname = paste('rnds_', n_start, '_', n_end, '.csv', sep='')
  x.dens <- seq(Kmin, Kmax, h) ^ (1 / (T2 - T1)) - 1
  write.csv(x.dens, 'x_dens.csv', row.names = FALSE)
  for(j in n_start:n_end){
    if (method == 'gt' || method == 't'){
      if(sum(is.na(params[j, ])) > 0){
        next
      }
    } else if (is.na(params[j])){
      next
    }
    
    date_indx = j
    i <- T1
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    
    # pdf and cdf for 5 year inflation
    cdf5Y <- CDFfromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)
    if(is.null(cdf5Y)){next}
    pdf5Y <- DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[1]]
    
    i <- T2
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    
    # Spline for 10 year inflation
    skip_to_next = FALSE
    tryCatch(spline10year <- GetSpline(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, 0.5), 
             error=function(e){skip_to_next <<- TRUE})
    if (skip_to_next){next}
    
    # Computes the forward density (5y5y in this case), uses rho = 0.5 (example).
    if(method == "t"){
      rho = params[j, 1]
      v = params[j, 2]
      if(!is.na(rho)){
        tdensity5y5y <- tCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                              T2, rho = rho, v = v, kswap)
        densMat[j, ] <- tdensity5y5y[,2]
      }
    }
    
    if(method == "Gauss"){
      rho = params[j]
      if(!is.na(rho)){
        density5y5y <- DensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                      T2, rho = rho, kswap)
        densMat[j, ] <- density5y5y[,2]
      }
    }
    
    if(method == "gt"){
      rho = params[j, 1]
      v1 = params[j, 2]
      v2 = params[j, 3]
      if(!is.na(rho)){
        density5y5y <- GtCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                              T2, rho = rho, v1=v1, v2=v2, kswap)
        densMat[j, ] <- density5y5y[,2]
      }
    }
    
    write.csv(densMat, fname, row.names = FALSE)
    cat(paste(j, ", ", sep = ""))
  }
  
  
  return(list(x.dens, densMat))
}

AllForwardDensitiesSaving <- function(T1, T2, params, n_start, n_end, n, method = "Gauss", Kmin, Kmax, h, CapList = newCapList, FloList = newFloList, 
                                      SWIL = newSWIL, Bonds = newBonds, OptionList = newOptionList, zone='ea'){
  m <- length(seq(Kmin, Kmax, h))
  densMat <- matrix(NA, n, m)
  fname = paste('rnds_', n_start, '_', n_end, '.csv', sep='')
  x.dens <- seq(Kmin, Kmax, h) ^ (1 / (T2 - T1)) - 1
  write.csv(x.dens, 'x_dens.csv', row.names = FALSE)
  for(j in n_start:n_end){
    if(sum(is.na(params[j, ])) > 0){
      next
    }
    date_indx = j
    i <- T1
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    
    # pdf and cdf for 5 year inflation
    cdf5Y <- CDFfromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)
    if(is.null(cdf5Y)){next}
    pdf5Y <- DensityFromCaps(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, Kmin, Kmax, h, 0.5)[[1]]
    
    i <- T2
    capStrikes <- as.numeric(colnames(CapList[[1]])) # the strikes for our caps
    floStrikes <- as.numeric(colnames(FloList[[1]])) # the strikes for our floors
    capPrices <- CapList[[i]][date_indx, ] # cap prices
    floPrices <- FloList[[i]][date_indx, ] # floor prices
    kswap <- SWIL[date_indx, i+1] / 100 # the swap rate
    bondPrice <- Bonds[date_indx, i] # the bond price
    combCap <- DerivedCapPrices(capPrices, floPrices, capStrikes, floStrikes, kswap, bondPrice, i, zone=zone)
    if(nrow(as.matrix(combCap)) < 4){
      cat(paste(j, "n, ", sep = ""))
      next
    }
    
    # Spline for 10 year inflation
    skip_to_next = FALSE
    tryCatch(spline10year <- GetSpline(combCap[,2]/10000, combCap[,1], kswap, bondPrice, i, 0.5), 
             error=function(e){skip_to_next <<- TRUE})
    if (skip_to_next){next}
    
    # Computes the forward density (5y5y in this case), uses rho = 0.5 (example).
    if(method == "t"){
      rho = params[j, 1]
      v = params[j, 2]
      if(!is.na(rho)){
        tdensity5y5y <- tCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                              T2, rho = rho, v = v, kswap)
        densMat[j, ] <- tdensity5y5y[,2]
      }
    }
    
    if(method == "Gauss"){
      rho = params[j]
      if(!is.na(rho)){
        density5y5y <- DensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                      T2, rho = rho, kswap)
        densMat[j, ] <- density5y5y[,2]
      }
    }
    
    if(method == "gt"){
      rho = params[j, 1]
      v1 = params[j, 2]
      v2 = params[j, 3]
      if(!is.na(rho)){
        tryCatch(
          {
            density5y5y <- GtCopulaDensityForward(spline10year, pdf5Y, cdf5Y, seq(Kmin, Kmax, h), seq(Kmin, Kmax, h), T1, 
                                                  T2, rho = rho, v1=v1, v2=v2, kswap)
            densMat[j, ] <- density5y5y[,2]
          }, error=function(e){skip_to_next <<- TRUE}
        )
        
      }
    }
    
    write.csv(densMat, fname, row.names = FALSE)
    cat(paste(j, ", ", sep = ""))
  }
  
  
  return(list(x.dens, densMat))
}

cond_tail_dep <- function(x){
  p = x[1]
  v = x[2]
  arg = - sqrt(v + 1) * sqrt((1 - p) / (1 + p))
  return(2 * pt(arg, df=v+1))
}














