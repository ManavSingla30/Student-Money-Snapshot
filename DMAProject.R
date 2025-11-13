# Load necessary libraries
# You may need to install these first using: 
# install.packages(c("readxl", "dplyr", "tidyr", "stringr", "ggplot2", "scales"))

library(readxl) # <--- CHANGED: Use readxl for Excel files
library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales) # For pie chart percentages

# --- Function to analyze data ---
analyze_student_data <- function(filepath) {
  
  # Suppress warnings
  options(warn = -1)
  
  # --- 1. Load Data ---
  tryCatch({
    # CHANGED: Use read_excel instead of read_csv
    # We guess the sheet name is "Form Responses 1" based on the old CSV name
    # If this fails, you might need to change the sheet name.
    # col_types = "text" reads all columns as character, just like before.
    df <- read_excel(filepath, 
                     sheet = "Form Responses 1", 
                     col_types = "text")
  }, error = function(e) {
    # Provide a more helpful error message
    print(paste("Error loading Excel file:", e$message))
    print(paste("Please check that the file", filepath, "exists and that the sheet is named 'Form Responses 1'."))
    stop()
  })
  
  # --- 2. Initial Data Inspection (Preprocessing) ---
  print("--- Initial Data Info ---")
  str(df) # R equivalent of .info()
  
  print("\n--- First 5 Rows ---")
  print(head(df))
  
  # --- 3. Data Cleaning (Preprocessing) ---
  
  # Create a copy (R does this by default on modification, but good practice)
  df_cleaned <- df
  
  # Clean column names (remove leading/trailing whitespace)
  names(df_cleaned) <- str_trim(names(df_cleaned))
  
  # Define new column names
  new_column_names <- c(
    'Timestamp' = 'timestamp',
    'Which year are you in?' = 'year_level',
    'Gender' = 'gender',
    'Do you receive a regular allowance or financial support from family?' = 'has_allowance',
    'Do you currently have a side hustle or part-time income?' = 'has_side_hustle',
    'What type of side hustle do you do?' = 'side_hustle_type',
    'How much do you typically earn per month from your side hustle?' = 'monthly_earning',
    'How many hours per week do you spend on your side hustle?' = 'weekly_hours',
    'Where do you spend most of your money?' = 'spending_categories',
    'Do you save money regularly?' = 'saves_regularly',
    'On average, how much do you save per month?' = 'monthly_savings',
    'Do you feel having a side hustle affects your studies?' = 'hustle_affects_studies',
    'If you don’t have a side hustle, are you interested in starting one?' = 'interested_in_hustle',
    'What motivates you most to do a side hustle?' = 'hustle_motivation'
  )
  
  # Rename columns using dplyr::rename
  # 'any_of' gracefully skips names that might not exist
  df_cleaned <- df_cleaned %>%
    # --- THIS IS THE FIX ---
    # We use rename_with to apply the new_column_names lookup.
    # .cols = any_of(...) finds all columns that are keys in our vector
    # ~ new_column_names[.] looks up the new name (value) for the old name (key)
    rename_with(~ new_column_names[.], .cols = any_of(names(new_column_names)))
  
  # Fill missing values in categorical columns
  categorical_cols <- c(
    'side_hustle_type', 'monthly_earning', 'weekly_hours', 
    'hustle_affects_studies', 'interested_in_hustle', 'hustle_motivation'
  )
  
  df_cleaned <- df_cleaned %>%
    mutate(across(any_of(categorical_cols), ~ replace_na(., 'Not Applicable'))) %>%
    mutate(across(any_of(categorical_cols), ~ recode(., 
                                                     'No' = 'Not Applicable', 
                                                     'N/A' = 'Not Applicable',
                                                     .default = .)))
  
  print("\n--- Cleaned Column Names ---")
  print(names(df_cleaned))
  
  # --- 3.5. Save Cleaned Data ---
  # NEW: Save the cleaned dataframe to a CSV file
  tryCatch({
    write.csv(df_cleaned, "cleaned_student_data.csv", row.names = FALSE)
    print("\n--- Successfully saved cleaned data to 'cleaned_student_data.csv' ---")
  }, error = function(e) {
    print(paste("Could not save cleaned CSV:", e$message))
  })
  
  # --- 4. Data Visualization ---
  
  # Set the aesthetic style for ggplot2
  theme_set(theme_minimal(base_size = 12))
  
  # Plot 1: Year Level Distribution
  p1 <- ggplot(df_cleaned, aes(x = year_level)) +
    # Reorder the x-axis by count, descending
    geom_bar(aes(x = reorder(year_level, year_level, function(x) -length(x))), fill = "#66aaff") +
    labs(title = 'Distribution of Students by Year Level',
         x = 'Year Level',
         y = 'Number of Students')
  print(p1)
  
  # Plot 2: Gender Distribution (Pie Chart)
  gender_counts <- df_cleaned %>%
    count(gender) %>%
    filter(!is.na(gender)) %>%
    mutate(prop = n / sum(n))
  
  p2 <- ggplot(gender_counts, aes(x = "", y = prop, fill = gender)) +
    geom_bar(stat = "identity", width = 1) +
    coord_polar("y", start = 0) + # This turns the bar chart into a pie chart
    geom_text(aes(label = percent(prop, accuracy = 0.1)), 
              position = position_stack(vjust = 0.5)) +
    labs(title = 'Gender Distribution', fill = 'Gender', x = NULL, y = NULL) +
    theme_void() + # Remove axis lines and labels
    theme(plot.title = element_text(hjust = 0.5))
  print(p2)
  
  # Plot 3: Side Hustle Status vs. Family Allowance
  p3 <- ggplot(df_cleaned, aes(x = has_side_hustle, fill = has_allowance)) +
    geom_bar(position = "dodge") + # 'dodge' places bars side-by-side
    labs(title = 'Side Hustle Status vs. Family Allowance',
         x = 'Has a Side Hustle?',
         y = 'Number of Students',
         fill = 'Receives Allowance?')
  print(p3)
  
  # Plot 4: Monthly Earnings from Side Hustle
  earning_order <- c(
    'Not Applicable', 'Less than ₹1,000', '₹1,000 – ₹5,000',
    '₹5,001 – ₹10,000', '₹10,001 – ₹15,000', '₹15,001 – ₹20,000',
    'More than ₹20,000', 'Prefer not to say'
  )
  
  # Set the factor levels to enforce a logical order on the y-axis
  df_cleaned$monthly_earning <- factor(df_cleaned$monthly_earning, levels = earning_order)
  
  p4 <- ggplot(df_cleaned, aes(y = monthly_earning)) +
    geom_bar(fill = "#88dd88") +
    labs(title = 'Monthly Earnings from Side Hustle',
         x = 'Number of Students',
         y = 'Earnings per Month (INR)') +
    scale_y_discrete(drop = FALSE) # Ensure all categories are shown
  print(p4)
  
  # Plot 5: Monthly Savings
  savings_order <- c(
    'Less than ₹500', '₹500 – ₹2,000', '₹2,001 – ₹5,000',
    '₹5,001 – ₹10,000', 'More than ₹10,000', 'Prefer not to say'
  )
  
  df_cleaned$monthly_savings <- factor(df_cleaned$monthly_savings, levels = savings_order)
  
  p5 <- ggplot(df_cleaned, aes(y = monthly_savings)) +
    geom_bar(fill = "#ffaa77") +
    labs(title = 'Average Monthly Savings',
         x = 'Number of Students',
         y = 'Savings per Month (INR)') +
    scale_y_discrete(drop = FALSE)
  print(p5)
  
  # Plot 6: Spending Categories
  tryCatch({
    spending_habits <- df_cleaned %>%
      select(spending_categories) %>%
      filter(!is.na(spending_categories)) %>%
      # This splits comma-separated strings into new rows
      separate_rows(spending_categories, sep = ",") %>%
      mutate(spending_categories = str_trim(spending_categories)) %>%
      count(spending_categories, sort = TRUE) # Counts occurrences
    
    p6 <- ggplot(spending_habits, aes(x = n, y = reorder(spending_categories, n))) +
      geom_col(fill = "#bb88ff") + # geom_col is for pre-counted data
      labs(title = 'Most Common Spending Categories',
           x = 'Number of Mentions',
           y = 'Category')
    print(p6)
  }, error = function(e) {
    print(paste("Could not plot spending categories:", e$message))
  })
  
  # Plot 7: How Side Hustle Affects Studies
  p7 <- ggplot(df_cleaned, aes(x = hustle_affects_studies)) +
    geom_bar(aes(x = reorder(hustle_affects_studies, hustle_affects_studies, function(x) -length(x))), fill = "#ff99cc") +
    labs(title = 'Perceived Effect of Side Hustle on Studies',
         x = 'Effect on Studies',
         y = 'Number of Students') +
    theme(axis.text.x = element_text(angle = 15, hjust = 1))
  print(p7)
  
  # Plot 8: Motivation for Side Hustle
  p8 <- ggplot(df_cleaned, aes(y = hustle_motivation)) +
    # Reorder y-axis by count, ascending (so highest is at the top)
    geom_bar(aes(y = reorder(hustle_motivation, hustle_motivation, function(x) length(x))), fill = "#44bbbb") +
    labs(title = 'Motivation for Having a Side Hustle',
         x = 'Number of Students',
         y = 'Motivation')
  print(p8)
  
}

# --- Main execution ---
# IMPORTANT: Changed this to the Excel file name
file_to_analyze <- "Student Money SnapShot.xlsx"
analyze_student_data(file_to_analyze)

