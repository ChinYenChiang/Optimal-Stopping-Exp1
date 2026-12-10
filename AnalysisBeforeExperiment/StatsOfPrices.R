library(jsonlite)
library(tidyr)
library(dplyr) # Add dplyr library
## Load the sine wave functions
source("trialGeneration/sineWaveFunctions.R")

nTrials = 50 # number of trials for experiment
# nTrials = 5 # number of trials for testing

nSteps = 10 # number of position

Positions = (1:nSteps)

starting = 1000

increasTroughMuList = increasTroughMuFunc(Positions, seq_len = nSteps) # Create Mean value at each position

decreasTroughMuList = decreasTroughMuFunc(Positions, seq_len = nSteps) # Create reverse pattern Mean value at each position

increasTroughSDList = rep(max(abs(increasTroughMuList-starting)), nSteps) # Create standard deviation at each position

decreasTroughSDList = rep(max(abs(decreasTroughMuList-starting)), nSteps) # Create reverse pattern standard deviation at each position

# Read the JSON data from the file
json_data <- readLines("generateTrials_sineWave.js")

# Remove the "allseqs = " prefix to get the pure JSON string
json_string <- sub("allseqs = ", "", json_data)

# Parse the JSON string into an R object
parsed_data <- fromJSON(json_string)

# Print the parsed data to verify
print(parsed_data)


increaseTroghPriceDF = data.frame(matrix(ncol = 10))
decreaseTroghPriceDF = data.frame(matrix(ncol = 10))
for (i in 1:nTrials) {
    increaseTroghPriceDF[i,] = parsed_data$increasTrough[[2]][[i]]
    decreaseTroghPriceDF[i,] = parsed_data$decreasTrough[[2]][[i]]
}

colnames(increaseTroghPriceDF) = 1:10
df = gather(increaseTroghPriceDF)
colnames(df) = c("Position", "Price")

# Summarize Price by Position
summary_df <- df %>%
  group_by(Position) %>%
  summarize(
    mean_price = mean(Price, na.rm = TRUE),
    median_price = median(Price, na.rm = TRUE),
    sd_price = sd(Price, na.rm = TRUE),
    min_price = min(Price, na.rm = TRUE),
    max_price = max(Price, na.rm = TRUE)
  ) %>%
  arrange(as.numeric(Position)) # Arrange by Position


summary_df = as.data.frame(summary_df)
summary_df$theoretical_mean = increasTroughMuList
summary_df$theoretical_sd = increasTroughSDList
print(summary_df)