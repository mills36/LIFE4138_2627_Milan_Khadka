#############

# This script looks at how the body mass (mg) of insects changes under different treatments
# It first reads insect body mass data (days 0, 7, 14, 21) for three
# treatments (Low, Moderate, High), checks and cleans it, then calculates
# mean, SD, n and SEM of mass per treatment per day and of percentage
# growth (day 0 to 21) per treatment. It prints both summaries and
# saves results into CSV files.

# Suggested improvements:
# Errors found and corrected:
# Error 1: pivot_longer() named the column "mass" but script uses "mass_mg"
# Error 2: a filter removed insects belonging to "High"
# Error 3: percentage growth multiplied by 1000 instead of 100
# Error 4: there was a typo within nn() instead of n
#Error 5: export_results() was never called, so no CSV files were saved

# Improvement: an "outputs" folder is now created so that all six CSV files
# are saved there, keeping results separate from the script and input data

#############

library(dplyr) #packages required for this script
library(tidyr) #packages required for this script

INPUT_CSV <- "insect_growth.csv" #the file to read in

#Addition 1:
#creating an outputs folder for all output files
dir.create("Q11_R_outputs", showWarnings = FALSE)

#output files the script will save, all inside outputs folder
OUTPUT_LONG <- "Q11_R_outputs/insect_growth_long.csv"
OUTPUT_SUMMARY <- "Q11_R_outputs/growth_summary.csv"
OUTPUT_GROWTH <- "Q11_R_outputs/percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "Q11_R_outputs/percentage_growth_summary.csv"
OUTPUT_WIDE <- "Q11_R_outputs/growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "Q11_R_outputs/growth_summary_transposed.csv"


TREATMENTS <- c("Low", "Moderate", "High") #defining a variables
MEASUREMENT_DAYS <- c(0, 7, 14, 21) #defining a variable

#reading and checking the data
load_data <- function(filename) {
  
  df <- read.csv(filename) #reading the file into a data frame
  
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  missing <- setdiff(required_columns, names(df))
  
  if (length(missing) > 0) {
    stop( #if anything is missing, stop the script?
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ") #??
      )
    )
  } 
  
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found") #stop the script if duplicate insect appear
  }
  
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  if (!all(sapply(df[mass_columns], is.numeric))) { #sapply checking mass column
    stop("Body mass columns must contain numeric values") #stop if mass column isn't numeric
  }
  
  return(df) #returning the checked data frame
}

#reshaping the data
reshape_data <- function(df) {
  
  long_data <- df %>%
    pivot_longer( #turning columns into rows
      cols = starts_with("mass_day"), 
      names_to = "day", #data going into new column called "day"
      #values_to = "mass" #Error 1: object 'mass_mg' not found error comes up. corrected in next line
      values_to = "mass_mg"
    )
    
  long_data$day <- as.numeric(
    sub("mass_day", "", long_data$day)
  )
  
  return(long_data)
}

clean_data <- function(df) { #removing bad data?
  
  df <- df %>%
    filter(treatment %in% TREATMENTS) #only keeps the rows belonging to treatment values
  
  #df <- df %>%
    #filter(treatment !="High") #keeping all rows expect the ones belonging to high?? 
#Error 2: seems like this is causing error because console error reads: Column `High` doesn't exist
  
  #Error 2 Corrected: filter now keeps all three treatments, including High
  df <- df %>%
    filter(treatment == "Low" | treatment == "Moderate" | treatment == "High")
  
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS) #keeping only days 0, 7, 14 and 21
  
  df <- df %>%
    filter(!is.na(mass_mg)) #not keeping missing value?
  
  df <- df %>%
    filter(mass_mg > 0) #values have to be above 0, otherwise remove it
  
  df <- df %>%
    arrange(treatment, individual, day) #data sorting
  
  return(df)
}
#doing some stats on the cleaned data
calculate_summary <- function(df) {
  
  summary <- df %>%
    group_by(treatment, day) %>% #summarising per treatment group per each day?
    summarise(
      mean_mass = mean(mass_mg),
      sd_mass = sd(mass_mg),
      n = n(),
      .groups = "drop" #?
    )
  
  summary$sem <- summary$sd_mass / sqrt(summary$n) #calculating SEM
  
  summary <- summary %>%
    arrange(treatment, day)
  
  return(summary) #sorting the summary and returning it
}


calculate_growth <- function(df) {
  
    growth_data <- df %>%
    filter(day %in% c(0, 21)) #keeping only the first and last days
  
  growth_data <- growth_data %>%
    pivot_wider( #turning days back into columns
      id_cols = c(individual, treatment),
      names_from = day,
      values_from = mass_mg,
      names_prefix = "day"
    )
  
  growth_data <- growth_data %>% #keeping insects with both day 0 and day 21 mass
    filter(!is.na(day0) & !is.na(day21))
  
  growth_data <- growth_data %>%
    mutate(
      percentage_growth = ((day21 - day0) / day0) * 100
      #percentage_growth = ((day21 - day0) / day0) * 1000
    ) #Error 3: calculates percentage growth but, it should be *100 instead of *1000
  
  growth_data <- growth_data %>%
    arrange(treatment, individual)
  
  return(growth_data) #zorts and returns the table
}

#calculates mean % growth per treatment
summarise_growth <- function(df) {
  
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth),
      sd_growth = sd(percentage_growth),
      #n = nn(), #Error 4: error message reads: could not find function "nn"
      n = n(),
      .groups = "drop"
    )
 
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)
  
  return(growth_summary)
}#calculates SEM and returns the table



reshape_summary <- function(summary) {
  
  mean_data <- summary %>%
    select(treatment, day, mean_mass) #works with only these columns
  
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment,
      values_from = mean_mass
    )
  
  wide_summary <- wide_summary %>%
    arrange(day) #turning treatments into columns and sorting it 
  
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS]
  )
  
  transposed <- t(mass_matrix)
  
  transposed <- as.data.frame(transposed)
  
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
  
  transposed$treatment <- rownames(transposed)
  
  transposed <- transposed %>%
    select(treatment, everything())
  
  return(
    list(
      wide = wide_summary,
      transposed = transposed
    )
  )
}
#function to save everything to CSV
export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {
  
  write.csv( 
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )
  
  write.csv( 
    summary,
    OUTPUT_SUMMARY,
    row.names = TRUE
  )
  
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )
  
  write.csv( 
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )
  
  write.csv( #
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )
  
  write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )
  
  cat("All results exported successfully.\n")
}


#runnning it all, calling each function in order
df <- load_data(INPUT_CSV)

long_data <- reshape_data(df)

long_data <- clean_data(long_data)

summary <- calculate_summary(long_data)

growth_data <- calculate_growth(long_data)

growth_summary <- summarise_growth(growth_data)

reshaped <- reshape_summary(summary)

cat("\nBody mass summary:\n") #print summary table to the screen
print(summary)

cat("\nPercentage growth summary:\n")  #print summary table to the screen
print(growth_summary)

#Error 5: No output files were saved. export_results was never called. 
#calling it now
export_results(long_data, summary, growth_data, growth_summary, reshaped)
