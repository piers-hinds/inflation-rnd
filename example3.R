# FORWARD DENSITY EXAMPLE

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

# need inflation swap data from 100 days before first observation
first_swil = read.csv('first_swil.csv')
first_swil$Date = as.Date(first_swil$Date, format='%d/%m/%Y')

window_size = 100
new_params5y5y_100 <- get_params(first_swil, window_size, '5y5y')

# This saves the densities as they are computed
TDensList55_100 <- AllForwardDensitiesSaving(5, 10, new_params5y5y_100, n_start=1, n_end=10, n, method = "t", 0.6, 1.8, 0.01)

# Gets moments and probs from the list of densities
TMomsandProbs_55_100 <- GetMomentsAndProbs(TDensList55_100, n, bins = 'new')

