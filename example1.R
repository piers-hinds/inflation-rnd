# ZERO COUPON EXAMPLE - 1, 2, 5, 10Y MOMENTS AND PROBABILITIES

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

# number of dates
n = 3553
# just for example so it runs quickly
n = 10

MomsandProbs1 <- ProbMomentsDF(1, 0.90, 1.12, 0.0005, n=n, bins = 'new')

MomsandProbs2 <- ProbMomentsDF(2, 0.8, 1.44, 0.0005, n=n, bins = 'new')

MomsandProbs5 <- ProbMomentsDF(5, 0.60, 1.76, 0.001, n=n, bins = 'new')

MomsandProbs10 <- ProbMomentsDF(10, 0.5, 2.2, 0.001, n=n, bins = 'new')


head(MomsandProbs1[[1]])

head(MomsandProbs1[[2]])