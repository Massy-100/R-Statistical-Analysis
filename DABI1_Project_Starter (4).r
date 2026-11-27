# Data file: Heart Disease Data
# Strategy: read in the data, skip the extra header rows,
# and rename columns to something easier to read.

# Read in the heartDiseaseData, and skip the
# extra header rows
heartDiseaseData = read.csv(
  'heart-disease', 
  skip = 2)

# Keep columns 1 thru 6
heartDiseaseSubset = heartDiseaseData[1:6] 

# Rename our columns to something easier
colnames(heartDiseaseSubset) = c('Year', 
                                 'Province',
                                 'MortRate',
                                 "PovertyRate",
                                 'EmpRate',
                                 'AvgHrlyEarn')

# Get the correlation between our numeric columns
cor(heartDiseaseSubset[c(1, 3, 4, 5, 6)])



# Data file: Emissions panel data
# Strategy: read in the data, and rename columns to something 
# easier to read.

panelEmissionsData = read.csv('panel-emissions.csv')

# Get the correlation between our numeric columns
cor(panelEmissionsData[2:11])


# Data file: Property crime data
# Strategy: read in the data, skip additional header rows,
# Remove "extra" columns, convert any data that wasn't interpreted
# as a number to numbers, and rename columns to something
# easier to read.
propCrimeData = read.csv('property-crime.csv',
                         skip = 2)

propCrimeSubset = propCrimeData[1:6]

colnames(propCrimeSubset) = c('Year', 
                              'Province',
                              'PropCrimePer100k',
                              'PolicePer100k',
                              'EmpRate',
                              'AvgHourlyEarn')

# Since R doesn't recognize the comma (thousands separator) as a valid
# number, we'll use the gsub() function to remove it (replace with nothing)
# then convert the column to a number type.
propCrimeSubset$PropCrimePer100k = as.numeric(gsub(',', 
                                                   '', 
                                                   propCrimeSubset$PropCrimePer100k))



# Data file: Poverty rate data
# Strategy: read in the data, and rename columns to something
# easier to read.

allPovData = read.csv('all-poverty-rate.csv')

colnames(allPovData) = c('Year', 
                         'Province',
                         'PovRateLoneParentFamily',
                         'MinWage',
                         'GovTrans',
                         'EmploymentRate',
                         'PovRateAllPersons')
