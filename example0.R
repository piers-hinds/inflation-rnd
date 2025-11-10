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

# Inflation swap data
head(SWIL)

# One year Caps
head(CapList[[1]])

# Five year Caps and Floors
head(OptionList[[5]])

# Bonds
head(Bonds)

# EXAMPLE OF DerivedCapPrices and DensityFromCaps
year = 1
idx = which(SWIL$Date == '2014-03-24')
cap_prices = CapList[[year]][idx, ]
floor_prices = FloList[[year]][idx, ]
cap_strikes = as.numeric(colnames(CapList[[year]]))
floor_strikes = as.numeric(colnames(FloList[[year]]))

cap_prices

swap_rate = SWIL[idx, year + 1] / 100
bond_price = Bonds[idx, year]

out = DerivedCapPrices(cap_prices, floor_prices, cap_strikes, floor_strikes, swap_rate, bond_price, year)
prices = out[, 2]
strikes = out[, 1]

plot(strikes, prices)

# The limits 0.9 and 1.1 should be changed depending on maturity - see other examples.
dens = DensityFromCaps(prices/10000, strikes, swap_rate, bond_price, year, 0.9, 1.1, 0.001, 0.5)

plot(dens[[1]], type='l')
plot(dens[[2]], type='l')











