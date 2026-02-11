# Chameleon Effect Analysis
# By: Joshua Zacharias, January 2026

# This R script is a continuation of data I collected in 2024 while I was working in the walgreens pharmacy
# I did this to test the Chameleon effect that I learned in AP Psych and to just have fun with Hypothesis 
# Testing that I learned in AP Stats. The methods of how I conducted this experiment are listed below.


getwd() # Check the current directory
setwd("C:/Users/Joshu/OneDrive/Desktop/Life Stuff/Chamelon Effect/ChamelonEffectData") #set the WD to be the folder with my data
dir() #check to see that all my data is in my folder

#import in data to R
lane1Data <- read.csv("Lane1.csv",header = TRUE) # Lane 1 is the lane closest to the window
lane1Data

lane2Data <- read.csv("Lane2.csv", header = TRUE) # Lane 2 is the window furthest from the window
lane2Data

lane3Data <- read.csv("Lane3.csv", header = TRUE)
lane3Data # Not actually 3rd lane but instead in in person interaction but wrote it wrong at the begining and couldn't fix it later

#check to see if there are any NA values
is.na(lane1Data)
is.na(lane2Data)
is.na(lane3Data)

sum(is.na(lane1Data)) # There are 24 NA values
sum(is.na(lane2Data)) # There are 12 NA values
sum(is.na(lane3Data)) # There are 5 NA values

str(lane1Data) # Check the structure of the variables
str(lane2Data)
str(lane3Data)

lane1Data <- as.data.frame(lane1Data)
lane2Data <- as.data.frame(lane2Data)
lane3Data <- as.data.frame(lane3Data)

lane1Data

#      X1Smile.Nice. X1Smile.NotNice. X1NoSmile.Nice. X1NoSmile.NotNice.
# 1          11.00            12.20           11.48              11.49
# 2          11.14            12.59           13.46              12.09
# 3          11.25            13.53              NA              12.36
# 4          11.38            14.22              NA              12.40
# 5          12.00               NA              NA              13.58
# 6          12.33               NA              NA              14.00
# 7          12.49               NA              NA              14.05
# 8          13.30               NA              NA              14.34
# 9          13.47               NA              NA              14.48
# 10         13.55               NA              NA                 NA
# 11         14.17               NA              NA                 NA
# 12         14.33               NA              NA                 NA
# 13         14.39               NA              NA                 NA

lane2Data

# X2Smile.Nice. X2Smile.NotNice. X2NoSmile.Nice. X2NoSmile.NotNice.
# 1         11.30            12.07           11.35              11.25
# 2         11.40            12.45           12.23              12.10
# 3         11.55            13.35              NA              12.25
# 4         12.34               NA              NA              14.11
# 5         12.55               NA              NA                 NA
# 6         13.49               NA              NA                 NA
# 7         13.50               NA              NA                 NA

lane3Data

# X3Smile.Nice. X3Smile.NotNice. X3NoSmile.Nice. X3NoSmile.NotNice.
# 1          11.1               NA              NA               13.4
# 2          12.1               NA              NA                 NA


#Null Hypothesis: People won't change their attitude even if I smile at them
#Alternative Hypothesis: People will change their attitude if I smile at them

#Since I am testing to see if there is a correlation between 2
#variables(If I am smiling and the attitude of the customer)
#This is a Chi-Square test for Homogeneity


#We will be setting the significance Value: 0.05
#If the p-value is less than 0.05, then we will have sufficient evidence to 
#reject our null hypothesis, otherwise we will fail to reject the null


#Checks for Homogeneity:
#1) This population was taken from the Pharmacy at Walgreens, to simulate 
# randomness, I used a Google RNG with the boundaries 1-2, and assigned the value
# "1" to indicate that I would smile at the customer and "2" indicates that I 
# would not smile at the customer. In both scenarios I would still have the same
# general attitude. 

#2) The population size for this experiment is the the number of people that
# go to Walgreens to pick up their prescriptions(N). Walgreens has over 1,400 
# locations, with 69 million vists per month, and fills over 1 billion
# prescriptions annually (https://www.marketingscoop.com/consumer/walgreens-statistics/),
# so it is very safe to assume that my sample population of smiling (n1) and 
# not smiling (n2) is less than 10% of people that pick up their prescriptions
# from Walgreens, therefore by the 10% condition, my trials are independent

#3 
  # As show with my work below, I created an expected counts matrix by combining 
  # all the data into one matrix. I did this by taking their counts and removing timestamps
  # and then plugging them into my custom expected counts functions that I made
  # the results of my matrix was this:
  
  #       Expected Counts
  #               Nice  Not Nice
  # Smile    16.042553  9.957447
  # No Smile 12.957447  8.042553

  # As you can see all of these values are > 5 therefore it passes the expected values check.
  

smile.nice.counts <- sum(!is.na(lane1Data$X1Smile.Nice)) + sum(!is.na(lane2Data$X2Smile.Nice)) + sum(!is.na(lane3Data$X3Smile.Nice))
smile.nice.counts # number of times I smiled and customers were nice

smile.notNice.counts <- sum(!is.na(lane1Data$X1Smile.NotNice)) + sum(!is.na(lane2Data$X2Smile.NotNice)) + sum(!is.na(lane3Data$X3Smile.NotNice))
smile.notNice.counts # number of times I smiled and customers were not nice

noSmile.nice.counts <- sum(!is.na(lane1Data$X1NoSmile.Nice)) + sum(!is.na(lane2Data$X2NoSmile.Nice)) + sum(!is.na(lane3Data$X3NoSmile.Nice))
noSmile.nice.counts # number of times where I did not smiled and the customers were nice

noSmile.notNice.counts <- sum(!is.na(lane1Data$X1NoSmile.NotNice)) + sum(!is.na(lane2Data$X2NoSmile.NotNice)) + sum(!is.na(lane3Data$X3NoSmile.NotNice))
noSmile.notNice.counts  # number of times where I did not smile and the customers where not nice



# observation matrix (this is what I want my observation matrix to look like, which i need to create my expected counts matrix)
#          nice    not nice
# smile    22      4
# no smile  7     14
#

observation_matrix <- matrix(c(smile.nice.counts, smile.notNice.counts, noSmile.nice.counts, noSmile.notNice.counts), nrow = 2, ncol = 2)
rownames(observation_matrix) <- c("Smile", "No Smile") 
colnames(observation_matrix) <- c("Nice", "Not nice") 
observation_matrix # Created my observation matrix here 


findExpectedCounts <- function(obs_matr) # function to automate expected counts
# formula for EC is (row total * column total) / grand total
{
  expected_count <- matrix(data= NA, nrow = nrow(obs_matr), ncol = ncol(obs_matr)) # creates an empty expected counts matrix
  grand_total <- sum(obs_matr) # gets the grand total of the matrix
  
  for (col in c(1:ncol(obs_matr))) #loops through entire matrix
  {
    for (row in c(1:nrow(obs_matr)))
    {
      rsum <- rowSums(obs_matr)[row] #gets the row sum and column sum 
      csum <- colSums(obs_matr)[col]
      expected_count[row,col] <- ((rsum * csum) / grand_total) # puts in the expected count in it's correct spot in the matrix
    }
  }
  return(expected_count) # returns matrix
}

expected_matrix <- findExpectedCounts(observation_matrix) #calls the expected counts function
expected_matrix <- as.table(expected_matrix) #turns the matrix into a table
names(dimnames(expected_matrix)) <- (c("", "Expected Counts")) # names the columns Expected counts (this is for visual appeal. I didn't set anything for rows on purpose)

row.names(expected_matrix) <- (c("Smile", "No Smile")) # Sets the variable names for the rows and cols
colnames(expected_matrix) <- (c("Nice", "Not Nice"))
expected_matrix


# Running the test
?chisq.test

x <- chisq.test(observation_matrix) # perform the chi-square test
x

# Results:
# Pearson's Chi-squared test with Yates' continuity correction
# 
# data:  observation_matrix
# X-squared = 10.849, df = 1, p-value = 0.0009882

# Since our p-value of 0.0009882 is less than our significance level
# of 0.05, we have convincing evidence to suggest that
# whether or not we smile to people, has an affect on percieved niceness
# of other people. Reject H0.



#Confounding variables:
# -I tried my best to do every customer from when I started my shift
# to when I ended my shift but unfortunately, during rushes (10am-11am and 3pm-4pm)
# -Niceness is a hard thing to measure so a better term is percieved nicess
# but again that is hard to measure and it prone to bias
# -This experiment also assumes that everyone had an average day and no one had
# a particularly good day or bad day

# This experiment is not very applicable as it was only done in this location.
# Therefore the results of this experiment can only be applied to that specific
# walgreens on that particular day.