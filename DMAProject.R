# --- Cell 1: Setup ---
# Run this cell to install (if needed) and load the tidyverse.
# install.packages("tidyverse") # Run this line once if you don't have it
install.packages("tidyverse")

library(tidyverse)
library(lubridate) # Part of tidyverse, good for dates

# Set options to suppress scientific notation and column type messages
options(scipen = 999, readr.show_col_types = FALSE)


# --- Cell 2: Load and Initial Inspection ---
# This cell defines the clean column names and loads the data.

# Define the 14 new column names
clean_col_names <- c(
  'Timestamp', 'Year_Level', 'Gender', 'Family_Support', 'Side_Hustle',
  'Side_Hustle_Type', 'Monthly_Earnings', 'Hours_Per_Week', 'Spending_Category',
  'Saving_Frequency', 'Monthly_Savings', 'Study_Impact', 'Interest_In_Side_Hustle',
  'Side_Hustle_Motivation'
)

# Load the data:
# - skip = 1 to skip the original messy header
# - col_names uses our clean list
# - trim_ws = TRUE cleans up extra spaces in the data
# - na = c("", "NA") treats empty strings as missing values
file_path <- "Student Money SnapShot.xlsx - Form Responses 1.csv"

# Error handling in case the file isn't found
tryCatch({
  df <- read_csv(
    file_path,
    col_names = clean_col_names,
    skip = 1,
    trim_ws = TRUE,
    na = c("", "NA")
  )
  
  print("--- File loaded successfully! ---")
  
  print("--- Original Data Head (First 6 Rows) ---")
  print(head(df))
  
  print("--- Original Data Info (Columns and Types) ---")
  glimpse(df)
  
}, error = function(e) {
  print(paste("Error loading file:", file_path))
  print("Please make sure the file is in the same folder as your R script,")
  print("or update the 'file_path' variable to the correct location.")
})


# --- Cell 3: Data Preprocessing and Cleaning ---
# This cell cleans NAs, recodes categories, and matches the Python script's logic.

if (exists("df")) {
  
  # 1. Convert Timestamp
  # ymd_hms = Year-Month-Day Hour-Minute-Second
  df_cleaned <- df %>%
    mutate(Timestamp = ymd_hms(Timestamp)) %>%
    
    # 2. Fill NA values for side hustle questions
    mutate(
      Side_Hustle_Type = replace_na(Side_Hustle_Type, "No Side Hustle"),
      Monthly_Earnings = replace_na(Monthly_Earnings, "No Side Hustle"),
      Hours_Per_Week = replace_na(Hours_Per_Week, "No Side Hustle")
    ) %>%
    
    # 3. Drop rows where key financial info is missing
    drop_na(Spending_Category, Saving_Frequency, Monthly_Savings) %>%
    
    # 4. Clean 'Side_Hustle_Type' (grouping multi-select answers)
    # recode() is the R/dplyr equivalent of Python's .replace()
    mutate(Side_Hustle_Type = recode(Side_Hustle_Type,
                                     "Freelancing (e.g., writing, graphic design, coding), Tutoring / Teaching, Online selling (e.g., e-commerce, thrift store), Content creation (e.g., YouTube, Instagram, blogging), Paid Internships" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Tutoring / Teaching, Online selling (e.g., e-commerce, thrift store)" = "Multiple Side Hustles",
                                     "Tutoring / Teaching, Online selling (e.g., e-commerce, thrift store)" = "Multiple Side Hustles",
                                     "Tutoring / Teaching, Online selling (e.g., e-commerce, thrift store), Content creation (e.g., YouTube, Instagram, blogging)" = "Multiple Side Hustles",
                                     "Tutoring / Teaching, Content creation (e.g., YouTube, Instagram, blogging)" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Content creation (e.g., YouTube, Instagram, blogging)" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Tutoring / Teaching" = "Multiple Side Hustles",
                                     "Online selling (e.g., e-commerce, thrift store), Paid Internships" = "Multiple Side Hustles",
                                     "Online selling (e.g., e-commerce, thrift store), Content creation (e.g., YouTube, Instagram, blogging), Paid Internships" = "Multiple Side Hustles",
                                     "Content creation (e.g., YouTube, Instagram, blogging), Paid Internships" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Online selling (e.g., e-commerce, thrift store)" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Tutoring / Teaching, Paid Internships" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Tutoring / Teaching, Content creation (e.g., YouTube, Instagram, blogging)" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Paid Internships" = "Multiple Side Hustles",
                                     "Freelancing (e.g., writing, graphic design, coding), Online selling (e.g., e-commerce, thrift store), Content creation (e.g., YouTube, Instagram, blogging)" = "Multiple Side Hustles",
                                     "Tutoring / Teaching, Online selling (e.g., e-commerce, thrift store), Content creation (e.g., YouTube, Instagram, blogging), Paid Internships" = "Multiple Side Hustles",
                                     "Nothing" = "No Side Hustle",
                                     "None" = "No Side Hustle",
                                     "-" = "No Side Hustle",
                                     "No" = "No Side Hustle"
                                     # 'Paid Internships,' was handled by trim_ws = TRUE in read_csv
    )
    ) %>%
    
    # 5. Clean 'Side_Hustle_Motivation' (grouping noisy text)
    mutate(Side_Hustle_Motivation = recode(Side_Hustle_Motivation,
                                           "Nothing I'm rich asf" = "No Motivation",
                                           "Nothing" = "No Motivation",
                                           "Don’t want" = "No Motivation",
                                           "." = "No Motivation",
                                           "All" = "All Motivations"
    )
    ) %>%
    
    # 6. Clean 'Monthly_Earnings'
    mutate(Monthly_Earnings = recode(Monthly_Earnings,
                                     "Prefer not to say" = "No Side Hustle"
    )
    )
  
  print("\n--- Data Cleaning Complete ---")
  
  print("\n--- Cleaned Data Head (First 5 Rows) ---")
  print(head(df_cleaned))
  
  print("\n--- Cleaned Data Info ---")
  glimpse(df_cleaned)
  
} else {
  print("\nDataFrame 'df' not found. Please run Cell 2 first.")
}


# --- Cell 4: Save Cleaned Data ---
# This cell saves the cleaned data to a new CSV in your working folder.

if (exists("df_cleaned")) {
  
  cleaned_file_name <- "Student_Money_SnapShot_Cleaned.csv"
  write_csv(df_cleaned, cleaned_file_name)
  
  print(paste("\nCleaned data saved to:", cleaned_file_name))
  print("You can find this file in your RStudio working directory (check the 'Files' tab).")
  
} else {
  print("\nCleaned DataFrame 'df_cleaned' not found. Please run Cell 3 first.")
}


# --- Cell 5: Visualization - Demographics ---
# This cell generates charts for Year Level, Gender, and Family Support.
# We use ggplot2, the main plotting tool in the tidyverse.
# fct_infreq() automatically orders the bars by frequency (most common first).

if (exists("df_cleaned")) {
  print("Generating demographic charts...")
  
  # Base theme for plots
  plot_theme <- theme_minimal() + 
    theme(plot.title = element_text(face = "bold"))
  
  # Bar chart for 'Year_Level'
  year_level_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Year_Level))) +
    geom_bar() +
    labs(title = "Distribution of Year Level", y = "Year Level", x = "Count") +
    plot_theme
  
  # Bar chart for 'Gender'
  gender_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Gender))) +
    geom_bar() +
    labs(title = "Distribution of Gender", y = "Gender", x = "Count") +
    plot_theme
  
  # Bar chart for 'Family_Support'
  family_support_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Family_Support))) +
    geom_bar() +
    labs(title = "Distribution of Family Support", y = "Family Support", x = "Count") +
    plot_theme
  
  # Display the charts (in RStudio, they will appear in the 'Plots' tab)
  print(year_level_chart)
  print(gender_chart)
  print(family_support_chart)
  
}


# --- Cell 6: Visualization - Side Hustle Details ---
# This cell generates charts related to side hustles.

if (exists("df_cleaned")) {
  print("Generating side hustle charts...")
  
  # Bar chart for 'Side_Hustle' (Yes/No)
  side_hustle_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Side_Hustle))) +
    geom_bar() +
    labs(title = "Distribution of Side Hustle", y = "Has Side Hustle", x = "Count") +
    plot_theme
  
  # Bar chart for 'Side_Hustle_Type'
  side_hustle_type_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Side_Hustle_Type))) +
    geom_bar() +
    labs(title = "Distribution of Side Hustle Type", y = "Side Hustle Type", x = "Count") +
    plot_theme
  
  # Bar chart for 'Monthly_Earnings'
  monthly_earnings_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Monthly_Earnings))) +
    geom_bar() +
    labs(title = "Distribution of Monthly Earnings", y = "Monthly Earnings", x = "Count") +
    plot_theme
  
  # Bar chart for 'Hours_Per_Week'
  hours_per_week_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Hours_Per_Week))) +
    geom_bar() +
    labs(title = "Distribution of Hours Per Week", y = "Hours Per Week", x = "Count") +
    plot_theme
  
  # Bar chart for 'Study_Impact'
  study_impact_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Study_Impact))) +
    geom_bar() +
    labs(title = "Distribution of Study Impact", y = "Impact on Studies", x = "Count") +
    plot_theme
  
  # Bar chart for 'Interest_In_Side_Hustle'
  interest_in_side_hustle_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Interest_In_Side_Hustle))) +
    geom_bar() +
    labs(title = "Distribution of Interest in Side Hustle", y = "Interest", x = "Count") +
    plot_theme
  
  # Bar chart for 'Side_Hustle_Motivation'
  side_hustle_motivation_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Side_Hustle_Motivation))) +
    geom_bar() +
    labs(title = "Distribution of Side Hustle Motivation", y = "Motivation", x = "Count") +
    plot_theme
  
  # Display the charts
  print(side_hustle_chart)
  print(side_hustle_type_chart)
  print(monthly_earnings_chart)
  print(hours_per_week_chart)
  print(study_impact_chart)
  print(interest_in_side_hustle_chart)
  print(side_hustle_motivation_chart)
}


# --- Cell 7: Visualization - Spending Categories ---
# This cell properly processes and visualizes the multi-select 'Spending_Category'

if (exists("df_cleaned")) {
  print("Processing and visualizing spending categories...")
  
  # This chain of functions:
  # 1. Splits each row's 'Spending_Category' string by the comma
  # 2. Creates a new row for each split-out category (unnest)
  # 3. Counts the occurrences of each category
  spending_df <- df_cleaned %>%
    mutate(Category = str_split(Spending_Category, ",")) %>%
    unnest(Category) %>%
    filter(Category != "") %>% # Remove any empty strings
    count(Category, name = "Count", sort = TRUE)
  
  # Create the chart
  # - geom_col() is used when you already have the count
  # - fct_reorder() sorts the y-axis categories based on the x-axis 'Count'
  spending_category_chart <- ggplot(spending_df, aes(y = fct_reorder(Category, Count), x = Count)) +
    geom_col() +
    labs(title = "Student Spending Habits", y = "Spending Category", x = "Number of Students") +
    plot_theme
  
  print(spending_category_chart)
}


# --- Cell 8: Visualization - Savings Habits ---
# This cell generates charts for saving frequency and amount.

if (exists("df_cleaned")) {
  print("Generating savings charts...")
  
  # Bar chart for 'Saving_Frequency'
  saving_frequency_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Saving_Frequency))) +
    geom_bar() +
    labs(title = "Distribution of Saving Frequency", y = "Saving Frequency", x = "Count") +
    plot_theme
  
  # Bar chart for 'Monthly_Savings'
  monthly_savings_chart <- ggplot(df_cleaned, aes(y = fct_infreq(Monthly_Savings))) +
    geom_bar() +
    labs(title = "Distribution of Monthly Savings", y = "Monthly Savings", x = "Count") +
    plot_theme
  
  # Display the charts
  print(saving_frequency_chart)
  print(monthly_savings_chart)
}

print("\n--- R Analysis complete! ---")

