# COMPLETE EXAMPLE IN PAPER

# working directory 
wd = ""

# read functions
source(paste(wd, 'FundamentalFunctions.R', sep="\\"))
source(paste(wd, 'UserFunctions.R', sep="\\"))

# set working directory to where data is located
setwd(paste(wd, 'data\\may23', sep="\\"))

# Reads in the data
SWIL <- GetSWIL(date_int = TRUE, fileName = 'SWIL.csv', na='#N/A')
Bonds <- Get10YBonds(date_int = TRUE, fileName = 'OIS.csv', na='#N/A')
OptionList = ReadOptions(date_int = TRUE, na='#N/A', suff='YR', total_cols=30)
CapList <- ReadCap(na='#N/A', suff='YR', num_strikes=14, total_cols=30)
FloList <- ReadFloor(na='#N/A', suff='YR', num_strikes=14, total_cols=30)

# For the MomsandProbs function - its hard coded
newCapList <- CapList
newFloList <- FloList
newOptionList <- OptionList
newBonds <- Bonds
newSWIL <- SWIL

# 5 year on 24/03/2014
year = 5
idx = which(newSWIL$Date == '2014-03-24')
cap_prices = newCapList[[year]][idx, ]
floor_prices = newFloList[[year]][idx, ]

cap_strikes = as.numeric(colnames(newCapList[[year]]))
floor_strikes = as.numeric(colnames(newFloList[[year]]))

swap_rate = newSWIL[idx, year + 1] / 100
bond_price = newBonds[idx, year]

out = DerivedCapPrices(cap_prices, floor_prices, cap_strikes, floor_strikes, swap_rate, bond_price, year)
prices = out[, 2]
strikes = out[, 1]
capPrices = out[, 2] / 10000
capStrikes = out[, 1]
bondPrice = bond_price
swapRate = swap_rate
maturity = year
smoothParameter = 0.5

n <- length(capPrices)
impVol <- array(NA, n)
capPrices <- capPrices / bondPrice

# Computing implied volatilities
for(j in 1:n){
  skip_to_next <- FALSE
  tryCatch(impVol[j] <- EuropeanOptionImpliedVolatility(type = "call", value=capPrices[j], 
                                                        (1 + swapRate)^maturity, (1+capStrikes[j])^maturity, 0, 0, 
                                                        maturity, 0.1), 
           error=function(e){skip_to_next <<- TRUE})
  if(skip_to_next){next}
  
}

impVol
plot(capStrikes, impVol)
# Defining pairs (K, \tilde{sigma})
K <- (1 + capStrikes)^maturity
tImpVol <- exp(impVol^2)
K <- K[!is.na(impVol)]
tImpVol <- tImpVol[!is.na(impVol)]
# Compute spline coefficients
mSpline <- smooth.spline(K, tImpVol, spar = smoothParameter)
# Spline evaluation across grid (with derivatives)
mSmile <- predict(mSpline, seq(0.86, 1.4, 0.001))
predK <- mSmile$x
plot(K, tImpVol)
lines(predK, mSmile$y)


dens = DensityFromCaps(prices/10000, strikes, swap_rate, bond_price, year, 0.9, 1.3, 0.001, 0.5)
plot(dens[[2]], type='l', lwd=2)


# PLOT 1a
plot(strikes, prices, 
     ylab='Price',
     xlab='Strike (k)')
points(strikes[1:6], prices[1:6], col='2', pch=16, cex=1.2)
points(strikes[7:14], prices[7:14], col='4', pch=16, cex=1.2)
abline(v=swap_rate, lty='dashed')

# PLOT 1b
plot(strikes, impVol, 
     ylab='Implied volatility',
     xlab='Strike (k)')
points(strikes[1:6], impVol[1:6], col='2', pch=16, cex=1.2)
points(strikes[7:14], impVol[7:14], col='4', pch=16, cex=1.2)


# PLOT 2a
plot(K, tImpVol, 
     ylab='Transformed implied volatility',
     xlab='Strike (K)',
     xlim=c(0.86, 1.4),
     ylim=c(1.0003, 1.0018))
points(K[1:6], tImpVol[1:6], col='2', pch=16, cex=1.2)
points(K[7:14], tImpVol[7:14], col='4', pch=16, cex=1.2)
lines(predK, mSmile$y, lwd=2)

# PLOT 2b
plot(dens[[2]], type='l', lwd=2,
     xlab='k',
     ylab='Density')