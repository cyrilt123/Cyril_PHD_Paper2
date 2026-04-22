###################
#Load Packages
###################

#install.packages("haven")

library(data.table)
library(haven)
#install.packages("DT")
library(DT)
library(htmlwidgets)

library(readxl)

library(ggplot2)

library(UpSetR)

library(gridExtra)
library(ggplotify)

library(bit64)


####################
#Load Data
####################

# Correct the folder path by escaping the backslashes
folder_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/Other_Sites/InputVAdata11102024/InputVAdata"

#Load .csv files
csv_files <- list.files(path = folder_path, pattern = "\\.csv$", full.names = TRUE)

for (file in csv_files) {
  dataset_name <- substr(basename(file), 1, 5)  # Extract the first four characters
  assign(dataset_name, fread(file))  # Load data and assign to a variable named after the first four characters
}

#Load .dta files
dta_files <- list.files(path = folder_path, pattern = "\\.dta$", full.names = TRUE)

for (file in dta_files) {
  dataset_name <- substr(basename(file), 1, 5)  # Extract the first four characters
  assign(dataset_name, as.data.table(read_dta(file)))  # Load data and assign to a variable named after the first four characters
}

#rm(IN02A, IN02C, BF021)


#ls()

#########################
#Cleaning the data sets
#########################

#Display the first 8 variable names of each dataset in the environment
for (dataset in ls()) {
  if (is.data.frame(get(dataset))) {  # Check if the object is a data frame
    cat("First 8 variables of", dataset, ":\n")
    print(head(colnames(get(dataset)), 8))
    cat("\n")
  }
}


# Rename variables in ET041
ET041 <- setnames(ET041, old = c("gender", "deathdate", "site"), new = c("sex", "dod", "hdss_name"))

# Rename variables in UG011
UG011 <- setnames(UG011, old = c("EventDate", "gender", "birth_date"), new = c("dod", "sex", "dob"))

# Rename variables in ZA011
ZA011 <- setnames(ZA011, old = c("Dob", "DoD", "Sex"), new = c("dob", "dod", "sex"))


# Rename variables in ZA021
ZA021 <- setnames(ZA021, old = c("HDSSName", "Sex"), new = c("hdss_name", "sex"))

# Rename variables in ZA031
ZA031 <- setnames(ZA031, old = "Sex", new = "sex")


#Load the code book

# Specify the file path
file_pathc <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Other_Files/code_book.csv"

# Load the CSV file using data.table's fread function
code_book <- fread(file_pathc)

# Display the first 10 rows
datatable(code_book[1:10, 1:10])


######################
#Select the relavant Variables
#######################

# Filter the code book to get only the variables that should be selected
selected_variables <- code_book[Variables_to_select == 1, iv5_indic]

for (dataset in ls()) {
  obj <- get(dataset)
  
  if (is.data.frame(obj)) {
    
    vars_to_keep <- intersect(names(obj), selected_variables)
    
    if (length(vars_to_keep) > 0) {
      
      if (data.table::is.data.table(obj)) {
        obj <- obj[, ..vars_to_keep]
      } else {
        obj <- obj[, vars_to_keep, drop = FALSE]
      }
      
      assign(dataset, obj)
    }
  }
}

rm(current_data)

ls()


# Convert all datasets to data.table (if not already)
dataset_names <- c("BD011", "BD013", "BD014", "GH011", "KE021",
                   "KE022", "MW011", "MZ011", "ET041", "UG011", 
                   "ZA011", "ZA021", "ZA031", "BF021")


# Define the datasets you want to convert dates for
datasets <- list("MZ011", "BF021", "BD014", "MW011")

# Loop through each dataset and convert the 'dod' and 'dob' columns to Date format
for (dataset_name in datasets) {
  # Use get() to retrieve the dataset by name
  dataset <- get(dataset_name)
  
  # Convert 'dod' and 'dob' columns to Date type, assuming they are in "d/m/Y" format
  dataset[, dod := as.Date(dod, format = "%d/%m/%Y")]
  dataset[, dob := as.Date(dob, format = "%d/%m/%Y")]
  
  # Assign the modified dataset back to its original name
  assign(dataset_name, dataset)
}



remove_labels <- function(dataset) {
  for (col in names(dataset)) {
    if (!is.null(attr(dataset[[col]], "label"))) {
      attr(dataset[[col]], "label") <- NULL  # Remove label attribute
    }
  }
  return(dataset)
}

# Apply the function to all datasets in dataset_names
for (dataset in dataset_names) {
  current_data <- get(dataset)
  current_data <- remove_labels(current_data)
  assign(dataset, current_data)
}


standardize_column_classes <- function(datasets) {
  reference_dataset <- datasets[[1]]
  
  for (i in seq_along(datasets)) {
    current_dataset <- datasets[[i]]
    
    for (col in names(reference_dataset)) {
      if (col %in% names(current_dataset)) {
        # Extract the primary class of the reference column
        reference_class <- class(reference_dataset[[col]])[1]  # Only take the first class
        
        if (reference_class == "Date" && is.character(current_dataset[[col]])) {
          # Attempt to convert character to Date
          current_dataset[[col]] <- as.Date(current_dataset[[col]], format = "%d-%m-%Y")  # Adjust format as necessary
        } else if (reference_class == "IDate" && is.character(current_dataset[[col]])) {
          # Convert character to IDate
          current_dataset[[col]] <- as.IDate(current_dataset[[col]], format = "%d-%m-%Y")  # For IDate
        } else if (reference_class == "factor" && is.character(current_dataset[[col]])) {
          # Convert character to factor
          current_dataset[[col]] <- as.factor(current_dataset[[col]])
        } else if (reference_class == "character" && is.factor(current_dataset[[col]])) {
          # Convert factor to character
          current_dataset[[col]] <- as.character(current_dataset[[col]])
        } else if (reference_class == "Date" && inherits(current_dataset[[col]], "IDate")) {
          # Convert IDate to Date
          current_dataset[[col]] <- as.Date(current_dataset[[col]])
        } else if (reference_class == "IDate" && inherits(current_dataset[[col]], "Date")) {
          # Convert Date to IDate
          current_dataset[[col]] <- as.IDate(current_dataset[[col]])
        } else if (reference_class == "numeric" && inherits(current_dataset[[col]], "integer64")) {
          # Convert integer64 to numeric
          current_dataset[[col]] <- as.numeric(current_dataset[[col]])
        } else if (reference_class == "integer64" && is.numeric(current_dataset[[col]])) {
          # Convert numeric to integer64
          current_dataset[[col]] <- as.integer64(current_dataset[[col]])
        } else {
          # General coercion for other types (suppress warnings for non-critical conversions)
          current_dataset[[col]] <- suppressWarnings(as(current_dataset[[col]], reference_class))
        }
      }
    }
    datasets[[i]] <- current_dataset
  }
  return(datasets)
}



# Convert all datasets to data.table and store them in a list
datasets <- lapply(dataset_names, function(x) as.data.table(get(x)))

# Standardize the column classes across all datasets
datasets <- standardize_column_classes(datasets)

# Combine all datasets into one master dataset
master_dataset <- rbindlist(datasets, fill = TRUE)

table(master_dataset$hdss_name)

str(master_dataset)

# Rename specific HDSS names in the master dataset
master_dataset[hdss_name == "Manyatta HDSS", hdss_name := "Manyatta"]
master_dataset[hdss_name == "Siaya HDSS", hdss_name := "Siaya"]
master_dataset[hdss_name == "BF021", hdss_name := "Nanoro"]
master_dataset[hdss_name == "Dakar", hdss_name := "Dhaka"]

# Verify the changes
unique(master_dataset$hdss_name)

table(master_dataset$hdss_name)
########################
#Variable name change
#######################

# Specify the file path
file_pathv <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Other_Files/variable_names.csv"

# Load the CSV file with variable name mappings
variable_names <- fread(file_pathv)

# Inspect the first few rows to verify the structure
#head(variable_names)

# Create vectors of old and new names
old_names <- variable_names$iv5_indic
new_names <- variable_names$new_variable_name

# Rename the columns in the master dataset
setnames(master_dataset, old = old_names, new = new_names, skip_absent = TRUE)

names(master_dataset)

table(master_dataset$hdss_name)
#########################
# Variables Tinkering
#########################
unique(master_dataset$hdss_name)

master_dataset[, dob := as.Date(dob, format = "%d-%m-%Y")]
master_dataset[, dod := as.Date(dod, format = "%d-%m-%Y")]

master_dataset[, age_at_death := as.numeric(difftime(dod, dob, units = "days")) / 365.25]
master_dataset[, yod := as.numeric(format(dod, "%Y"))]


# Calculate the count of missing values in 'yod' for each 'hdss_name'
master_dataset[, .(Missing_YOD_Count = sum(is.na(yod))), by = hdss_name]

master_dataset[, .(
  Missing_YOD_Count = sum(is.na(yod)),
  Non_Missing_YOD_Count = sum(!is.na(yod))
), by = hdss_name]



# Convert IndividualId column to character type
master_dataset[, IndividualId := as.character(IndividualId)]
#Check variables type

# Function to calculate missing values percentage
calculate_missing_percentage <- function(x) {
  round(sum(is.na(x)) / length(x) * 100, 2)
}

# Create the summary table
variable_summary <- data.table(
  variable_name = names(master_dataset),
  variable_type = sapply(master_dataset, class),
  missing_percentage = sapply(master_dataset, calculate_missing_percentage)
)

# Print the summary tabledatatable(variable_summary)

datatable(variable_summary)
# List of age group variables in order from youngest to oldest
age_group_vars <- c("<1mnths", "1-11mnths", "01-Apr", "May-14", "15-49", "50-64", "65=>")

# # Create an empty list to store the unique values for each variable
# unique_values <- list()
# 
# # Loop through the age group variables and extract unique values
# for (var in age_group_vars) {
#   unique_values[[var]] <- unique(master_dataset[[var]])
# }
# 
# # Print the list of unique values for each variable
# print(unique_values)


# Initialize 'age_group' with NA as character type
master_dataset[, age_group := NA_character_]

unique(master_dataset$hdss_name)

# Loop through the age group variables and update 'age_group' based on condition
for (var in age_group_vars) {
  # Check if 'age_group' is NA and the variable's value is one of the specified valid values
  master_dataset[is.na(age_group) & get(var) %in% c("y", "Y", "yes", "1"), age_group := var]
}

table(master_dataset$age_group)


# Remove rows where hdss_name is missing
master_dataset <- master_dataset[!is.na(hdss_name)]

unique(master_dataset$hdss_name)

# Function to generate a random 10-digit number
generate_random_id <- function(n) {
  sample(1e9:(1e10 - 1), n, replace = FALSE)
}

unique(master_dataset$hdss_name)

# Identify rows where IndividualId is missing
missing_id_indices <- which(is.na(master_dataset$IndividualId))

# Replace missing IndividualId values with random unique 10-digit numbers
if (length(missing_id_indices) > 0) {
  master_dataset[missing_id_indices, IndividualId := generate_random_id(length(missing_id_indices))]
}

#sum(is.na(master_dataset$IndividualId))

unique(master_dataset$hdss_name)






# Remove rows where yod is missing
master_dataset <- master_dataset[!is.na(yod)]

unique(master_dataset$hdss_name)

sum(is.na(master_dataset$yod))

# Fill missing age_group values based on age_at_death
master_dataset[is.na(age_group) & age_at_death < 1/12, age_group := "<1mnths"]
master_dataset[is.na(age_group) & age_at_death >= 1/12 & age_at_death < 1, age_group := "1-11mnths"]
master_dataset[is.na(age_group) & age_at_death >= 1 & age_at_death < 5, age_group := "01-Apr"]
master_dataset[is.na(age_group) & age_at_death >= 5 & age_at_death < 15, age_group := "May-14"]
master_dataset[is.na(age_group) & age_at_death >= 15 & age_at_death < 50, age_group := "15-49"]
master_dataset[is.na(age_group) & age_at_death >= 50 & age_at_death < 65, age_group := "50-64"]
master_dataset[is.na(age_group) & age_at_death >= 65, age_group := "65=>"]

table(master_dataset$age_group)

# Create the new Tobacco variable
master_dataset[, Tobacco := ifelse(Tobacco1 == "y" | Tobacco2 == "y" | Tobacco3 == "y", "y", "n")]

# remove the original Tobacco variables
master_dataset[, c("Tobacco1", "Tobacco2", "Tobacco3") := NULL]

# Inspect the distribution of the new 'gender' variable
table(master_dataset$hdss_name, master_dataset$sex)


master_dataset$gender <- NA

# Set 'gender' based on 'sex' conditions
master_dataset$gender[master_dataset$sex == 1] <- 1
master_dataset$gender[master_dataset$sex == 2] <- 0


# Override 'gender' based on 'Gender' column conditions where 'gender' is not already set
master_dataset$gender[is.na(master_dataset$gender) & master_dataset$Gender %in% c("1", "y", "Y")] <- 1
master_dataset$gender[is.na(master_dataset$gender) & !master_dataset$Gender %in% c("1", "y", "Y", NA)] <- 0


# Inspect the distribution of the new 'gender' variable
table(master_dataset$hdss_name, master_dataset$gender)

#names(master_dataset)

# List of columns to delete
columns_to_delete <- c("dob", "dod", "65=>", "50-64",
                       "15-49", "May-14", "01-Apr", "1-11mnths", 
                       "<1mnths", "age_at_death", "Gender", "sex")

# Remove the specified columns from the dataset
master_dataset[, (columns_to_delete) := NULL]

unique(master_dataset$hdss_name)
# Specify the file path where you want to save the CSV
output_file_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/master_dataset.csv"

# Write the master_dataset to a CSV file
fwrite(master_dataset, file = output_file_path)



unique_yod_by_hdss <- master_dataset[, .(unique_yod = list(unique(yod))), 
                                     by = hdss_name]

unique_yod_by_hdss <- master_dataset[, .(unique_yod = list(sort(unique(yod)))), 
                                     by = hdss_name][order(hdss_name)]
# View the results
datatable(unique_yod_by_hdss)


# Create a data table with counts of yod, ordered by hdss_name and yod
yod_count_by_hdss <- master_dataset[, .N, by = .(hdss_name, yod)][order(hdss_name, yod)]

# View the result
#datatable(yod_count_by_hdss)




# Create the bubble plot
ggplot(yod_count_by_hdss, aes(x = hdss_name, y = yod)) +
  geom_point(aes(size = N), alpha = 0.7) +  # Use point size to represent count (N)
  scale_y_continuous(breaks = seq(2000, 2022, by = 2), limits = c(2000, 2022)) +  # Set y-axis scale
  labs(title = "Yearly Death Counts by HDSS Site",
       x = "HDSS Site",
       y = "Year of Death (yod)",
       size = "Count of Deaths (N)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels for better readability

library(dplyr)

#Check age groups

table(master_dataset$age_group)

# Fix Excel-mangled labels
master_dataset[age_group %in% c("May-14", "5-14"), age_group := "5-14"]
master_dataset[age_group %in% c("01-Apr", "1-4", "1-04"), age_group := "1-4"]

unique(master_dataset$age_group)
table(master_dataset$age_group, useNA = "ifany")

yod_age_by_hdss <- master_dataset %>%
  filter(!is.na(hdss_name), !is.na(yod), !is.na(age_group)) %>%
  group_by(hdss_name, yod, age_group) %>%
  summarise(N = n(), .groups = "drop")

ggplot(yod_age_by_hdss, aes(x = yod, y = age_group)) +
  geom_point(aes(size = N), alpha = 0.7) +
  facet_wrap(~ hdss_name, scales = "free_y") +
  scale_x_continuous(breaks = seq(2000, 2022, by = 2), limits = c(2000, 2022)) +
  labs(
    title = "Yearly Death Counts by HDSS Site and Age Group",
    x = "Year of Death (yod)",
    y = "Age group",
    size = "Count of deaths (N)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Convert any factor to character first (just in case)
master_dataset[, age_group := as.character(age_group)]





#Delete HDSS that dont have relavnat data (2018- 2021)

# Specify the hdss_name values to be deleted

# hdss_names_to_delete <- c("Chakaria", "Manyatta HDSS", "Matlab",
#                           "Urban-1 HDSS", "NAVRONGO")
# 
# # Delete rows where hdss_name matches any of the specified values
# master_dataset <- master_dataset[!(hdss_name %in% hdss_names_to_delete)]

hdss_names_to_delete <- c("NAVRONGO") #, "Manhica")
 
# # Delete rows where hdss_name matches any of the specified values
master_dataset <- master_dataset[!(hdss_name %in% hdss_names_to_delete)]

master_dataset <- master_dataset[yod >= 2018 & yod <= 2021]

unique(master_dataset$hdss_name)
# Set the desired order for the HDSS sites
desired_hdss_order <- c("Agincourt", "AHRI", "DIMAMO","Manhica", "Karonga", "Siaya",
                        "Harar", "Haramaya","Kersa","Nanoro", "Chakaria",
                        "Manyatta", "Matlab", "Dhaka")

# Apply the desired order to the hdss_name column as a factor
master_dataset[, hdss_name := factor(hdss_name, levels = desired_hdss_order)]


unique(master_dataset$hdss_name)

# Remove rows where 'hdss_name' is NA or an empty string
master_dataset <- master_dataset[!is.na(hdss_name) & hdss_name != ""]


master_dataset <- master_dataset[!is.na(gender)]

master_dataset[, age_group_collapsed := NA_character_]

master_dataset[
  age_group %in% c("<1mnths", "1-11mnths", "1-4", "5-14"),
  age_group_collapsed := "0-14"
]

master_dataset[age_group == "15-49", age_group_collapsed := "15-49"]
master_dataset[age_group == "50-64", age_group_collapsed := "50-64"]
master_dataset[age_group == "65=>",  age_group_collapsed := "65=>"]

unique(master_dataset$age_group_collapsed)

# Overwrite age_group with the collapsed version
master_dataset[, age_group := age_group_collapsed]

# drop the temporary variable
master_dataset[, age_group_collapsed := NULL]

unique(master_dataset$age_group)
table(master_dataset$age_group, useNA = "ifany")

master_dataset <- master_dataset[!is.na(age_group)]

master_dataset[, age_group := factor(
  age_group,
  levels = c("0-14", "15-49", "50-64", "65=>"),
  ordered = TRUE
)]

names(master_dataset)

###########################################################################
#Sanity Check for Manhica
###########################################################################
conditions <- c(
  "TB", "HIV", "HPT", "HD", "DM", "Asthma", "Epilepsy",
  "Cancer", "COPD", "Dimentia", "Stroke", "KD", "LD"
)


#library(data.table)

manhica_dist <- master_dataset[
  hdss_name == "Manhica",
  lapply(.SD, function(x) {
    n_present <- sum(x == 1, na.rm = TRUE)
    n_total   <- sum(!is.na(x))
    pct       <- round(100 * n_present / n_total, 1)
    list(
      N_present = n_present,
      N_total   = n_total,
      Percent   = pct
    )
  }),
  .SDcols = conditions
]

# Convert to long, tidy table
manhica_dist_long <- rbindlist(
  lapply(names(manhica_dist), function(v) {
    data.table(
      Condition  = v,
      N_present  = manhica_dist[[v]][[1]],
      N_total    = manhica_dist[[v]][[2]],
      Percent    = manhica_dist[[v]][[3]]
    )
  })
)

manhica_dist_long


master_dataset <- master_dataset[!hdss_name %in% c("Manhica", "Manyatta")]


unique(master_dataset$hdss_name)
table(master_dataset$hdss_name)



###########################################################################
#General Counts
###########################################################################

# keep only rows where at least ONE 
#chronic condition is present (== 1) and drop rows where all are 0 or NA.
# List of variables to recode
variables_to_recode <- c("marriage_status", "TB", "HIV", "HPT", "HD", "DM",
                         "Asthma", "Epilepsy", "Cancer", "COPD", "Dimentia",
                         "KD", "LD", "Alcohol", "Tobacco", "Stroke")

# Function to recode the values
recode_values <- function(x) {
  x <- as.character(x)  # Ensure the variable is of character type
  x[x %in% c("y", "Y", "1")] <- "1"
  x[x %in% c("n", "N", "0", ".", "", "-", "DKN", NA)] <- "0"
  return(as.numeric(x))  # Convert to numeric type (0 and 1)
}

# Apply the recoding function to each specified variable
for (var in variables_to_recode) {
  if (var %in% names(master_dataset)) {
    master_dataset[[var]] <- recode_values(master_dataset[[var]])
  } else {
    warning(paste("Variable", var, "does not exist in the dataset."))
  }
}

conditions <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                "Cancer","COPD","Dimentia","Stroke","KD","LD")

# ---- 1) Check condition levels are only 0/1 (allow NA) ----
# Make sure condition columns are numeric (your recode should do this, but we verify)
for (v in conditions) {
  if (v %in% names(master_dataset)) {
    master_dataset[[v]] <- as.numeric(master_dataset[[v]])
  }
}

# Identify any condition variables that have values outside {0,1,NA}
bad_levels <- lapply(conditions, function(v) {
  vals <- unique(master_dataset[[v]])
  vals <- vals[!is.na(vals)]
  vals[!(vals %in% c(0, 1))]
})

names(bad_levels) <- conditions

# Keep only those with problems
bad_levels <- bad_levels[sapply(bad_levels, length) > 0]

if (length(bad_levels) > 0) {
  print("⚠️ Some condition variables contain values other than 0/1:")
  print(bad_levels)
  stop("Fix the variables above before dropping rows with no conditions.")
} else {
  message("✅ All condition variables contain only 0/1 (and possibly NA).")
}

# # ---- 2) Drop rows with NO condition present (all 0/NA) ----
# master_dataset[, n_conditions := rowSums(.SD == 1, na.rm = TRUE), .SDcols = conditions]
# 
# # see how many would be dropped
# message("Rows with no condition present: ", sum(master_dataset$n_conditions == 0))
# 
# # Drop them
# master_dataset <- master_dataset[n_conditions > 0]
# 
# # If you don't need the helper column anymore
# master_dataset[, n_conditions := NULL]



##########################
#Table 1
#########################


# master_dataset[, sex := fcase(
#   gender == 0, "Female",
#   gender == 1, "Male",
#   default = NA_character_
# )]
# 
# 
# table(master_dataset$sex, useNA = "ifany")
# 
# # Count by HDSS and sex
# tab_sex <- master_dataset[!is.na(sex),
#                           .N,
#                           by = .(hdss_name, sex)]
# 
# # Total per HDSS
# tab_total <- master_dataset[!is.na(sex),
#                             .N,
#                             by = hdss_name]
# setnames(tab_total, "N", "Total_N")
# 
# # Merge totals back
# tab_sex <- merge(tab_sex, tab_total, by = "hdss_name")
# 
# # Format N (%)
# tab_sex[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]
# 
# # Wide table
# table1 <- dcast(tab_sex,
#                 hdss_name ~ sex,
#                 value.var = "N_pct")
# 
# # Add Total column
# table1 <- merge(table1, tab_total, by = "hdss_name")
# table1[, Total := sprintf("%d (100%%)", Total_N)]
# table1[, Total_N := NULL]
# 
# # Ensure both Female and Male columns exist
# for (col in c("Female", "Male")) {
#   if (!col %in% names(table1)) table1[, (col) := "0 (0.0%)"]
# }
# 
# # Order columns and rows
# setcolorder(table1, c("hdss_name", "Female", "Male", "Total"))
# setorder(table1, hdss_name)
# 
# table1
# 
# # Overall counts by sex
# overall_sex <- master_dataset[!is.na(sex), .N, by = sex]
# 
# # Grand total
# overall_N <- sum(overall_sex$N)
# 
# # Format N (%)
# overall_sex[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / overall_N)]
# 
# overall_row <- dcast(
#   overall_sex,
#   . ~ sex,
#   value.var = "N_pct"
# )
# 
# overall_row[, hdss_name := "Overall"]
# overall_row[, Total := sprintf("%d (100%%)", overall_N)]
# 
# # Ensure column order matches Table 1
# setcolorder(overall_row, c("hdss_name", "Female", "Male", "Total"))
# 
# 
# overall_row <- dcast(
#   overall_sex,
#   . ~ sex,
#   value.var = "N_pct"
# )
# 
# overall_row[, hdss_name := "Overall"]
# overall_row[, Total := sprintf("%d (100%%)", overall_N)]
# 
# # Ensure column order matches Table 1
# setcolorder(overall_row, c("hdss_name", "Female", "Male", "Total"))
# 
# table1_final <- rbind(table1, overall_row, fill = TRUE)
# 
# table1_final


# # Calculate the total number of entries in the dataset
# total_count <- nrow(master_dataset)
# 
# # Calculate N and % for each hdss_name site in N(%) format
# hdss_site_summary <- master_dataset[, .('N(%)'= paste0(.N, " (", round(.N / total_count * 100, 2), "%)")),
#                                     by = hdss_name]
# 
# # Order the summary table by hdss_name alphabetically
# hdss_site_summary <- hdss_site_summary[order(hdss_name)]
# 
# # Calculate the overall totals across all sites
# total_row <- data.table(hdss_name = "Total", 'N(%)' = paste0(total_count, " (100%)"))
# 
# # Add the total row to the summary table
# hdss_site_summary <- rbind(hdss_site_summary, total_row)
# 
# # Create the datatable
# datatable_outputo <- datatable(hdss_site_summary)
# 
# # Save the HTML file
# output_file_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/overall_hdss_summary.html"
# saveWidget(datatable_outputo, file = output_file_path, selfcontained = TRUE)
# 
# # Print the final summary table in the RStudio Viewer
# datatable_outputo

#library(data.table)

# ---- Map HDSS -> Region (as you specified) ----
# ---- Map HDSS -> Region ----
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

# Attach region to master_dataset (so we can compute regional totals correctly)
master_dataset <- merge(master_dataset, region_map, by = "hdss_name", all.x = TRUE)

# Optional QC: check if any HDSS has missing region mapping
if (any(is.na(master_dataset$region))) {
  print(unique(master_dataset[is.na(region), hdss_name]))
  stop("Some HDSS sites have no region mapping. Update region_map.")
}

# ---- Recompute HDSS x sex table (same logic you already used) ----
tab_sex <- master_dataset[!is.na(sex),
                          .N,
                          by = .(region, hdss_name, sex)]

tab_total <- master_dataset[!is.na(sex),
                            .N,
                            by = .(region, hdss_name)]
setnames(tab_total, "N", "Total_N")

tab_sex <- merge(tab_sex, tab_total, by = c("region", "hdss_name"))
tab_sex[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]

table1 <- dcast(tab_sex, region + hdss_name ~ sex, value.var = "N_pct")

table1 <- merge(table1, tab_total, by = c("region", "hdss_name"))
table1[, Total := sprintf("%d (100%%)", Total_N)]
table1[, Total_N := NULL]

for (col in c("Female", "Male")) if (!col %in% names(table1)) table1[, (col) := "0 (0.0%)"]

setcolorder(table1, c("region", "hdss_name", "Female", "Male", "Total"))

# ---- Regional totals (Female/Male % within region) ----
reg_sex <- master_dataset[!is.na(sex),
                          .N,
                          by = .(region, sex)]

reg_total <- master_dataset[!is.na(sex),
                            .N,
                            by = region]
setnames(reg_total, "N", "Total_N")

reg_sex <- merge(reg_sex, reg_total, by = "region")
reg_sex[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]

reg_row <- dcast(reg_sex, region ~ sex, value.var = "N_pct")
reg_row <- merge(reg_row, reg_total, by = "region")
reg_row[, Total := sprintf("%d (100%%)", Total_N)]
reg_row[, Total_N := NULL]
reg_row[, hdss_name := "Regional total"]

for (col in c("Female", "Male")) if (!col %in% names(reg_row)) reg_row[, (col) := "0 (0.0%)"]
setcolorder(reg_row, c("region", "hdss_name", "Female", "Male", "Total"))

# ---- Overall row (already in your code, but recompute here with region present) ----
overall_sex <- master_dataset[!is.na(sex), .N, by = sex]
overall_N <- sum(overall_sex$N)
overall_sex[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / overall_N)]

overall_row <- dcast(overall_sex, . ~ sex, value.var = "N_pct")
overall_row[, `:=`(region = "Overall", hdss_name = "Overall", Total = sprintf("%d (100%%)", overall_N))]
overall_row[, "." := NULL]  # in case '.' column exists somewhere
for (col in c("Female", "Male")) if (!col %in% names(overall_row)) overall_row[, (col) := "0 (0.0%)"]
setcolorder(overall_row, c("region", "hdss_name", "Female", "Male", "Total"))

# ---- Order HDSS within each region (using your preferred order) ----
hdss_order <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  order = 1:12
)

table1 <- merge(table1, hdss_order, by = "hdss_name", all.x = TRUE)

region_levels <- c("Southern Africa", "East Africa", "West Africa", "South Asia")
table1[, region := factor(region, levels = region_levels)]
reg_row[, region := factor(region, levels = region_levels)]

setorder(table1, region, order)
table1[, order := NULL]

# ---- Insert regional total after each region ----
out <- rbindlist(lapply(region_levels, function(r) {
  rbind(
    table1[region == r],
    reg_row[region == r],
    fill = TRUE
  )
}), use.names = TRUE, fill = TRUE)

# Add overall row at the end
table1_with_region_totals <- rbind(out, overall_row, fill = TRUE)

# Drop region column if you don’t want it displayed (optional)
# table1_with_region_totals[, region := NULL]

table1_with_region_totals


#################
# Counts by age
################

# # Count by HDSS and age group
# tab_age <- master_dataset[
#   , .N,
#   by = .(hdss_name, age_group)
# ]
# 
# # Total per HDSS
# tab_total <- master_dataset[
#   , .N,
#   by = hdss_name
# ]
# setnames(tab_total, "N", "Total_N")
# 
# # Merge totals back
# tab_age <- merge(tab_age, tab_total, by = "hdss_name")
# 
# # Format N (%)
# tab_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]
# 
# 
# table_age <- dcast(
#   tab_age,
#   hdss_name ~ age_group,
#   value.var = "N_pct"
# )
# 
# # Add Total column
# table_age <- merge(table_age, tab_total, by = "hdss_name")
# table_age[, Total := sprintf("%d (100%%)", Total_N)]
# table_age[, Total_N := NULL]
# 
# 
# # Ensure all age-group columns exist
# for (col in c("0-14", "15-49", "50-64", "65=>")) {
#   if (!col %in% names(table_age)) {
#     table_age[, (col) := "0 (0.0%)"]
#   }
# }
# 
# setcolorder(
#   table_age,
#   c("hdss_name", "0-14", "15-49", "50-64", "65=>", "Total")
# )
# 
# setorder(table_age, hdss_name)
# 
# # Overall counts by age group
# overall_age <- master_dataset[
#   , .N,
#   by = age_group
# ]
# 
# overall_N <- sum(overall_age$N)
# 
# overall_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / overall_N)]
# 
# overall_row <- dcast(
#   overall_age,
#   . ~ age_group,
#   value.var = "N_pct"
# )
# 
# overall_row[, hdss_name := "Overall"]
# overall_row[, Total := sprintf("%d (100%%)", overall_N)]
# 
# setcolorder(
#   overall_row,
#   c("hdss_name", "0-14", "15-49", "50-64", "65=>", "Total")
# )
# 
# table_age_final <- rbind(table_age, overall_row, fill = TRUE)
# 
# table_age_final


# # Map gender levels to "Male" and "Female"
# master_dataset[, gender := factor(gender, levels = c(0, 1), labels = c("Female", "Male"))]
# 
# # Calculate count and percentage by hdss_name and gender
# gender_hdss_summary <- master_dataset[, .(N = .N), by = .(hdss_name, gender)]
# gender_hdss_summary[, Total := sum(N), by = hdss_name]
# gender_hdss_summary[, Percentage := round(N / Total * 100, 2)]
# gender_hdss_summary[, N_Percentage := paste0(N, " (", Percentage, "%)")]
# 
# # Reshape the data to have gender levels as columns
# gender_hdss_wide <- dcast(gender_hdss_summary, hdss_name ~ gender,
#                           value.var = "N_Percentage", fill = "0 (0%)")
# 
# # Calculate row totals
# row_totals <- master_dataset[, .N, by = hdss_name]
# row_totals[, Total := paste0(N, " (100%)")]
# 
# # Merge row totals with the wide table
# gender_hdss_wide <- merge(gender_hdss_wide, row_totals[, .(hdss_name, Total)],
#                           by = "hdss_name", all.x = TRUE)
# 
# # Set the correct column order
# gender_hdss_wide <- gender_hdss_wide[, c("hdss_name", "Female", "Male", "Total"), with = FALSE]
# 
# # Calculate column totals
# column_totals <- sapply(gender_hdss_wide[, -1, with = FALSE], function(col) {
#   counts <- as.numeric(gsub(" .*", "", col))
#   total_count <- sum(counts)
#   total_percentage <- round(total_count / sum(row_totals$N) * 100, 2)
#   paste0(total_count, " (", total_percentage, "%)")
# })
# 
# # Create a "Total" row, including it in the hdss_name column
# total_row <- as.list(c("Total", column_totals))
# 
# # Add the "Total" row as the last entry in the table
# gender_hdss_wide <- rbind(gender_hdss_wide, total_row, fill = TRUE)
# 
# gender_hdss_wide[, V1 := NULL]
# 
# # Create the final summary table
# datatable_outputg <- datatable(gender_hdss_wide)
# 
# # Save the HTML file
# output_file_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/gender_summary.html"
# saveWidget(datatable_outputg, file = output_file_path, selfcontained = TRUE)
# 
# # Print the final summary table in the RStudio Viewer
# datatable_outputg
# 



# ---- Map HDSS -> Region ----
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

master_dataset <- merge(master_dataset, region_map, by = "hdss_name", all.x = TRUE)

# QC check
if (any(is.na(master_dataset$region))) {
  print(unique(master_dataset[is.na(region), hdss_name]))
  stop("Some HDSS sites have no region mapping.")
}


# Count by Region, HDSS and age group
tab_age <- master_dataset[
  , .N,
  by = .(region, hdss_name, age_group)
]

# Total per HDSS
tab_total <- master_dataset[
  , .N,
  by = .(region, hdss_name)
]
setnames(tab_total, "N", "Total_N")

# Merge totals back
tab_age <- merge(tab_age, tab_total, by = c("region", "hdss_name"))

# Format N (%)
tab_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]

# Wide table
table_age <- dcast(
  tab_age,
  region + hdss_name ~ age_group,
  value.var = "N_pct"
)

# Add Total column
table_age <- merge(table_age, tab_total, by = c("region", "hdss_name"))
table_age[, Total := sprintf("%d (100%%)", Total_N)]
table_age[, Total_N := NULL]

for (col in c("0-14", "15-49", "50-64", "65=>")) {
  if (!col %in% names(table_age)) {
    table_age[, (col) := "0 (0.0%)"]
  }
}


# Regional age-group counts
reg_age <- master_dataset[
  , .N,
  by = .(region, age_group)
]

reg_total <- master_dataset[
  , .N,
  by = region
]
setnames(reg_total, "N", "Total_N")

reg_age <- merge(reg_age, reg_total, by = "region")
reg_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / Total_N)]

reg_row <- dcast(
  reg_age,
  region ~ age_group,
  value.var = "N_pct"
)

reg_row <- merge(reg_row, reg_total, by = "region")
reg_row[, hdss_name := "Regional total"]
reg_row[, Total := sprintf("%d (100%%)", Total_N)]
reg_row[, Total_N := NULL]

# Ensure all columns exist
for (col in c("0-14", "15-49", "50-64", "65=>")) {
  if (!col %in% names(reg_row)) {
    reg_row[, (col) := "0 (0.0%)"]
  }
}

overall_age <- master_dataset[
  , .N,
  by = age_group
]

overall_N <- sum(overall_age$N)
overall_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / overall_N)]

overall_row <- dcast(
  overall_age,
  . ~ age_group,
  value.var = "N_pct"
)

overall_row[, `:=`(
  region = "Overall",
  hdss_name = "Overall",
  Total = sprintf("%d (100%%)", overall_N)
)]

for (col in c("0-14", "15-49", "50-64", "65=>")) {
  if (!col %in% names(overall_row)) {
    overall_row[, (col) := "0 (0.0%)"]
  }
}


overall_age <- master_dataset[
  , .N,
  by = age_group
]

overall_N <- sum(overall_age$N)
overall_age[, N_pct := sprintf("%d (%.1f%%)", N, 100 * N / overall_N)]

overall_row <- dcast(
  overall_age,
  . ~ age_group,
  value.var = "N_pct"
)

overall_row[, `:=`(
  region = "Overall",
  hdss_name = "Overall",
  Total = sprintf("%d (100%%)", overall_N)
)]

for (col in c("0-14", "15-49", "50-64", "65=>")) {
  if (!col %in% names(overall_row)) {
    overall_row[, (col) := "0 (0.0%)"]
  }
}

region_levels <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

table_age[, region := factor(region, levels = region_levels)]
reg_row[, region := factor(region, levels = region_levels)]

setorder(table_age, region, hdss_name)

table_age_with_regions <- rbindlist(
  lapply(region_levels, function(r) {
    rbind(
      table_age[region == r],
      reg_row[region == r],
      fill = TRUE
    )
  }),
  fill = TRUE
)

table_age_final <- rbind(table_age_with_regions, overall_row, fill = TRUE)

setcolorder(
  table_age_final,
  c("region", "hdss_name", "0-14", "15-49", "50-64", "65=>", "Total")
)

table_age_final



#######################
# Counts by Age
#######################

# unique(master_dataset$age_group)
# 
# master_dataset <- master_dataset[!is.na(age_group)]
# 
# 
# # Update the age_group variable by combining the selected levels into "0-14"
# master_dataset[, age_group := ifelse(age_group %in% c("<1mnths", "1-11mnths",
#                                                       "01-Apr", "May-14"), "0-14", 
#                                      age_group)]
# 
# # Ensure the age_group levels are properly ordered
# master_dataset[, age_group := factor(age_group, levels = c("0-14", "15-49", "50-64", "65=>"))]
# 
# # View the unique levels to confirm the update
# unique(master_dataset$age_group)
# 
# 
# 
# # Define the correct order for the age groups
# age_group_order <- c("0-14", "15-49", "50-64", "65=>")
# 
# # Calculate count and percentage by hdss_name and age_group
# age_group_hdss_summary <- master_dataset[, .(N = .N), by = .(hdss_name, age_group)]
# age_group_hdss_summary[, Total := sum(N), by = hdss_name]
# age_group_hdss_summary[, Percentage := round(N / Total * 100, 2)]
# age_group_hdss_summary[, N_Percentage := paste0(N, " (", Percentage, "%)")]
# 
# # Reshape the data to have age_group levels as columns
# age_group_hdss_wide <- dcast(age_group_hdss_summary, hdss_name ~ age_group,
#                              value.var = "N_Percentage", fill = "0 (0%)")
# 
# # Calculate row totals
# row_totals <- master_dataset[, .N, by = hdss_name]
# row_totals[, Total := paste0(N, " (100%)")]
# 
# # Merge row totals with the wide table
# age_group_hdss_wide <- merge(age_group_hdss_wide, row_totals[, .(hdss_name, Total)],
#                              by = "hdss_name", all.x = TRUE)
# 
# # Set the correct column order
# age_group_hdss_wide <- age_group_hdss_wide[, c("hdss_name", age_group_order, "Total"), with = FALSE]
# 
# # Calculate column totals
# column_totals <- sapply(age_group_hdss_wide[, -1, with = FALSE], function(col) {
#   counts <- as.numeric(gsub(" .*", "", col))
#   total_count <- sum(counts)
#   total_percentage <- round(total_count / sum(row_totals$N) * 100, 2)
#   paste0(total_count, " (", total_percentage, "%)")
# })
# 
# # Create a "Total" row, including it in the hdss_name column
# total_row <- as.list(c("Total", column_totals))
# 
# # Add the "Total" row as the last entry in the table
# age_group_hdss_wide <- rbind(age_group_hdss_wide, total_row, fill = TRUE)
# 
# age_group_hdss_wide[, V1 := NULL]
# 
# # Create the final summary table
# datatable_output <- datatable(age_group_hdss_wide)
# 
# output_file_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/age_group_summary.html"
# saveWidget(datatable_output, file = output_file_path, selfcontained = TRUE)
# 
# # Print the final summary table in the RStudio Viewer
# datatable_output


###################################
#Tabulating the Chronic Condition
###################################

# 
# conditions <- c(
#   "TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
#   "Cancer","COPD","Dimentia","Stroke","KD","LD"
# )
# 
# # Total population per HDSS (denominator)
# hdss_totals <- master_dataset[, .N, by = hdss_name]
# setnames(hdss_totals, "N", "Total_pop")
# 
# # Count number of people with each condition by HDSS
# hdss_conditions <- master_dataset[
#   ,
#   lapply(.SD, function(x) sum(x == 1, na.rm = TRUE)),
#   by = hdss_name,
#   .SDcols = conditions
# ]
# 
# # Merge denominators
# hdss_conditions <- merge(hdss_conditions, hdss_totals, by = "hdss_name")
# 
# # Convert to N (%)
# for (v in conditions) {
#   hdss_conditions[, (v) := sprintf(
#     "%d (%.1f%%)",
#     get(v),
#     100 * as.numeric(sub(" .*", "", get(v))) / Total_pop
#   )]
# }
# 
# 
# hdss_conditions[, Total := sprintf("%d (100%%)", Total_pop)]
# hdss_conditions[, Total_pop := NULL]
# 
# # Overall population size
# overall_pop <- nrow(master_dataset)
# 
# # Overall condition counts
# overall_conditions <- master_dataset[
#   ,
#   lapply(.SD, function(x) sum(x == 1, na.rm = TRUE)),
#   .SDcols = conditions
# ]
# 
# # Format overall row
# overall_row <- data.table(hdss_name = "Overall")
# 
# for (v in conditions) {
#   overall_row[, (v) := sprintf(
#     "%d (%.1f%%)",
#     overall_conditions[[v]],
#     100 * overall_conditions[[v]] / overall_pop
#   )]
# }
# 
# overall_row[, Total := sprintf("%d (100%%)", overall_pop)]
# 
# 
# table_conditions_final <- rbind(
#   hdss_conditions,
#   overall_row,
#   fill = TRUE
# )
# 
# setcolorder(
#   table_conditions_final,
#   c("hdss_name", conditions, "Total")
# )
# 
# table_conditions_final



# # List of variables to recode
# variables_to_recode <- c("marriage_status", "TB", "HIV", "HPT", "HD", "DM",
#                          "Asthma", "Epilepsy", "Cancer", "COPD", "Dimentia",
#                          "KD", "LD", "Alcohol", "Tobacco", "Stroke")

# # Function to recode the values
# recode_values <- function(x) {
#   x <- as.character(x)  # Ensure the variable is of character type
#   x[x %in% c("y", "Y", "1")] <- "1"
#   x[x %in% c("n", "N", "0", ".", "", "-", "DKN", NA)] <- "0"
#   return(as.numeric(x))  # Convert to numeric type (0 and 1)
# }
# 
# # Apply the recoding function to each specified variable
# for (var in variables_to_recode) {
#   if (var %in% names(master_dataset)) {
#     master_dataset[[var]] <- recode_values(master_dataset[[var]])
#   } else {
#     warning(paste("Variable", var, "does not exist in the dataset."))
#   }
# }

# View the first few rows to confirm the recoding
#head(master_dataset[, ..variables_to_recode])
# Identify all "region.x" and "region.y" columns (including duplicates)
rx <- which(names(master_dataset) == "region.x")
ry <- which(names(master_dataset) == "region.y")

master_dataset[, region := fifelse(
  !is.na(master_dataset[[rx[1]]]),
  master_dataset[[rx[1]]],
  master_dataset[[ry[1]]]
)]

master_dataset[, c("region.x", "region.y") := NULL]



conditions <- c(
  "TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
  "Cancer","COPD","Dimentia","Stroke","KD","LD"
)

# --- HDSS -> Region mapping (edit if needed) ---
# ---- Map HDSS -> Region ----
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

# Attach region to master_dataset
# Standardise/overwrite region using the mapping (no merge, no duplicates)
master_dataset[region_map, region := i.region, on = "hdss_name"]


# QC: ensure all HDSS are mapped
if (any(is.na(master_dataset$region))) {
  print(unique(master_dataset[is.na(region), hdss_name]))
  stop("Some HDSS sites have no region mapping. Update region_map.")
}

# -----------------------------
# 1) HDSS-level prevalence table
# -----------------------------
hdss_totals <- master_dataset[, .N, by = .(region, hdss_name)]
setnames(hdss_totals, "N", "Total_pop")

hdss_counts <- master_dataset[
  ,
  lapply(.SD, function(x) sum(x == 1, na.rm = TRUE)),
  by = .(region, hdss_name),
  .SDcols = conditions
]

hdss_conditions <- merge(hdss_counts, hdss_totals, by = c("region", "hdss_name"))

# Convert each condition column to "N (x%)" using HDSS denominator
for (v in conditions) {
  hdss_conditions[, (v) := sprintf(
    "%d (%.1f%%)",
    get(v),
    100 * get(v) / Total_pop
  )]
}

hdss_conditions[, Total := as.character(Total_pop)]
hdss_conditions[, Total_pop := NULL]

# -----------------------------
# 2) Region-level totals (prevalence within region)
# -----------------------------
region_totals <- master_dataset[, .N, by = region]
setnames(region_totals, "N", "Total_pop")

region_counts <- master_dataset[
  ,
  lapply(.SD, function(x) sum(x == 1, na.rm = TRUE)),
  by = region,
  .SDcols = conditions
]

region_table <- merge(region_counts, region_totals, by = "region")
region_table[, hdss_name := "Regional total"]

for (v in conditions) {
  region_table[, (v) := sprintf(
    "%d (%.1f%%)",
    get(v),
    100 * get(v) / Total_pop
  )]
}

region_table[, Total := as.character(Total_pop)]
region_table[, Total_pop := NULL]

# -----------------------------
# 3) Overall totals (prevalence in full sample)
# -----------------------------
overall_pop <- nrow(master_dataset)

overall_counts <- master_dataset[
  ,
  lapply(.SD, function(x) sum(x == 1, na.rm = TRUE)),
  .SDcols = conditions
]

overall_row <- data.table(region = "Overall", hdss_name = "Overall")
for (v in conditions) {
  overall_row[, (v) := sprintf(
    "%d (%.1f%%)",
    overall_counts[[v]],
    100 * overall_counts[[v]] / overall_pop
  )]
}
overall_row[, Total := as.character(overall_pop)]

# -----------------------------
# 4) Bind in order: by region blocks + overall
# -----------------------------
region_levels <- c("Southern Africa", "East Africa", "West Africa", "South Asia")
hdss_conditions[, region := factor(region, levels = region_levels)]
region_table[, region := factor(region, levels = region_levels)]

setorder(hdss_conditions, region, hdss_name)

table_conditions_with_regions <- rbindlist(
  lapply(region_levels, function(r) {
    rbind(
      hdss_conditions[region == r],
      region_table[region == r],
      fill = TRUE
    )
  }),
  fill = TRUE
)

table_conditions_final <- rbind(table_conditions_with_regions, overall_row, fill = TRUE)

setcolorder(table_conditions_final, c("region", "hdss_name", conditions, "Total"))

table_conditions_final


################
#Table
###############


# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate counts and percentages for each hdss_name and condition
# condition_summary <- master_dataset[, lapply(.SD, function(x) {
#   N <- sum(x == 1, na.rm = TRUE)
#   Total <- .N
#   Percentage <- round((N / Total) * 100, 2)
#   paste0(N, " (", Percentage, "%)")
# }), by = hdss_name, .SDcols = chronic_conditions]
# 
# # Calculate row totals for each hdss_name
# condition_summary[, Row_Total := sapply(1:nrow(condition_summary), function(i) {
#   counts <- as.numeric(gsub(" .*", "", condition_summary[i, ..chronic_conditions]))
#   total_count <- sum(counts)
#   total_percentage <- round((total_count / sum(counts)) * 100, 2)  
#   paste0(total_count, " (", total_percentage, "%)")
# })]
# 
# # Calculate column totals
# column_totals <- master_dataset[, lapply(.SD, function(x) {
#   N <- sum(x == 1, na.rm = TRUE)
#   Total <- .N
#   Percentage <- round((N / Total) * 100, 2)
#   paste0(N, " (", Percentage, "%)")
# }), .SDcols = chronic_conditions]
# 
# # Calculate total for the Row_Total column
# total_row_total <- sum(as.numeric(gsub(" .*", "", condition_summary$Row_Total)))
# total_row_percentage <- round((total_row_total / sum(as.numeric(gsub(" .*", "", condition_summary$Row_Total)))) * 100, 2)
# total_row_total_formatted <- paste0(total_row_total, " (", total_row_percentage, "%)")
# 
# # Add the "Total" label and column totals
# column_totals <- data.table(hdss_name = "Total", column_totals, Row_Total = total_row_total_formatted)
# 
# # Combine the summary with the totals row
# condition_summary <- rbind(condition_summary, column_totals, fill = TRUE)
# 
# # Create the datatable
# datatable_outputc <- datatable(condition_summary)
# 
# # Save the HTML file
# output_file_path <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/chronic_conditions_summary.html"
# saveWidget(datatable_outputc, file = output_file_path, selfcontained = TRUE)
# 
# # Print the final summary table in the RStudio Viewer
# datatable_outputc
# 
# #### Manhica doesnt seem to have any of the conditions we require.
# 
# hdss_names_to_delete1 <- c("Manhica")
# 
# # # Delete rows where hdss_name matches any of the specified values
# master_dataset <- master_dataset[!(hdss_name %in% hdss_names_to_delete1)]
# 
# table(master_dataset$hdss_name)

######################################
# Plots per condition per site
######################################

#### Raw numbers Plot

# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD")
# 
# # Melt the data into long format for ggplot2
# condition_long <- melt(master_dataset[, .SD, by = hdss_name, .SDcols = chronic_conditions],
#                        id.vars = "hdss_name", variable.name = "Condition", value.name = "Has_Condition")
# 
# # Calculate the number of people with the condition for each hdss_name and condition
# condition_summary_long <- condition_long[, .(Count = sum(Has_Condition == 1, na.rm = TRUE)), 
#                                          by = .(hdss_name, Condition)]
# 
# # Define custom breaks for the y-axis
# custom_breaks <- c(seq(0, 1000, by = 200), seq(1000, max(condition_summary_long$Count, na.rm = TRUE), by = 500))
# 
# # Plot the data with the title centered
# ggplot(condition_summary_long, aes(x = hdss_name, y = Count, color = Condition, group = Condition)) +
#   geom_line(size = 1) +
#   geom_point(size = 2) +
#   theme_minimal() +
#   labs(title = "Number of People with Conditions per Site",
#        x = "HDSS Site",
#        y = "Number of People with Condition") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         legend.title = element_text(size = 10),
#         legend.text = element_text(size = 8),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold")) +  # Center the title
#   scale_y_continuous(breaks = custom_breaks, expand = c(0, 0))  # Custom y-axis scale
# 


######Propotions Plot


# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Calculate the total number of people in each site (hdss_name)
# site_totals <- master_dataset[, .N, by = hdss_name]
# 
# # Melt the data into long format for ggplot2
# condition_long <- melt(master_dataset[, .SD, by = hdss_name, .SDcols = chronic_conditions],
#                        id.vars = "hdss_name", variable.name = "Condition", value.name = "Has_Condition")
# 
# # Calculate the proportion of people with the condition for each hdss_name and condition
# condition_summary_long <- condition_long[, .(Proportion = sum(Has_Condition == 1, na.rm = TRUE) / .N), 
#                                          by = .(hdss_name, Condition)]
# 
# # Merge the site totals to scale the proportion by the total number of people at each site
# condition_summary_long <- merge(condition_summary_long, site_totals, by = "hdss_name")
# condition_summary_long[, Proportion := Proportion * 100]  # Convert to percentage
# 
# # Define custom breaks for the y-axis
# custom_breaks <- c(seq(0, 100, by = 5))
# 
# # Plot the data with the title centered
# proportion_plot <- ggplot(condition_summary_long, aes(x = hdss_name, y = Proportion, color = Condition, group = Condition)) +
#   geom_line(size = 1) +
#   geom_point(size = 2) +
#   theme_minimal() +
#   labs(title = "Proportion of People with Conditions per Site",
#        x = "HDSS Site",
#        y = "Proportion (%) of People with Condition") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         legend.title = element_text(size = 10),
#         legend.text = element_text(size = 8),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold")) +  # Center the title
#   scale_y_continuous(breaks = custom_breaks, expand = c(0, 0))  # Custom y-axis scale in percentage
# 
# # Display the plot
# print(proportion_plot)
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_plot.png")
# ggsave(output_file_path, plot = proportion_plot, width = 10, height = 6, dpi = 300, bg = "white")
# 


### With regions

# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD", "Stroke")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Ensure region exists (SAFE update join; avoids region.x/region.y)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[region_map, region := i.region, on = "hdss_name"]

# QC
stopifnot(!any(is.na(master_dataset$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
master_dataset[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Long format for prevalence calculations
# -----------------------------
condition_long_site <- melt(
  master_dataset[, c("region","hdss_name", chronic_conditions), with = FALSE],
  id.vars = c("region","hdss_name"),
  variable.name = "Condition",
  value.name = "Has_Condition"
)

# -----------------------------
# 2) Site-level prevalence (percent)
# -----------------------------
site_summary <- condition_long_site[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, hdss_name, Condition)
]

# -----------------------------
# 3) Region-level prevalence (percent) -> inserted BEFORE sites
# -----------------------------
region_summary <- condition_long_site[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, Condition)
]
region_summary[, hdss_name := "Regional total"]

# Combine
condition_summary_long <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 4) Ordering: Regional overall first, then sites within each region
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

condition_summary_long[hdss_order, site_order := i.site_order, on = "hdss_name"]
condition_summary_long[hdss_name == "Regional total", site_order := 0]

# -----------------------------
# Labels: keep your labels/titles
# Regional totals shown as "{Region} Overall"
# -----------------------------
condition_summary_long[, x_label := as.character(hdss_name)]
condition_summary_long[
  hdss_name == "Regional total",
  x_label := paste0(as.character(region), " Overall")
]

# Unique key per region+label so labels repeat safely across regions
condition_summary_long[, x_key_chr := paste(region, x_label, sep = " | ")]

# Ordered x levels by region, then site_order (Overall first)
x_levels_key <- condition_summary_long[
  , .(x_key_chr),
  by = .(region, site_order, x_label)
][order(region, site_order), unique(x_key_chr)]

condition_summary_long[, x_key := factor(x_key_chr, levels = x_levels_key)]

# Map x_key -> axis label (strip "Region | ")
x_lab_map <- setNames(
  gsub("^.*\\|\\s*", "", levels(condition_summary_long$x_key)),
  levels(condition_summary_long$x_key)
)

# -----------------------------
# 5) Vertical lines at each region OVERALL (robust)
#    (previous regex failed because label is "{Region} Overall", not "| Overall")
# -----------------------------
x_lookup <- unique(condition_summary_long[, .(x_key, hdss_name)])
x_lookup[, x_pos := as.numeric(x_key)]
vlines_overall <- x_lookup[hdss_name == "Regional total", x_pos]

# -----------------------------
# 6) Dark, high-contrast palette (no pastel pinks)
# -----------------------------
cond_pal <- c(
  TB       = "#B22222",  # firebrick
  HIV      = "#8B0000",  # dark red
  HPT      = "#DAA520",  # goldenrod
  HD       = "#556B2F",  # dark olive green
  DM       = "#006400",  # dark green
  Asthma   = "#2E8B57",  # sea green
  Epilepsy = "#008B8B",  # dark cyan
  Cancer   = "#1E90FF",  # dodger blue
  COPD     = "#00008B",  # dark blue
  Dimentia = "#4B0082",  # indigo
  KD       = "#6A3D9A",  # deep purple
  LD       = "#8B4513",  # saddle brown
  Stroke   = "#2F4F4F"   # dark slate gray
)

missing_cols <- setdiff(unique(condition_summary_long$Condition), names(cond_pal))
if (length(missing_cols) > 0) cond_pal[missing_cols] <- "#000000"

# -----------------------------
# 7) Plot (publication-ready) -- keep your labels/titles
# -----------------------------
proportion_plot <- ggplot(
  condition_summary_long,
  aes(x = x_key, y = Proportion, color = Condition, group = Condition)
) +
  # thin grey line at each region overall
  geom_vline(
    xintercept = vlines_overall,
    colour = "grey40",
    linewidth = 0.8,
    linetype = "solid",
    alpha = 0.9
  ) +
  geom_line(linewidth = 1.35, alpha = 0.95) +
  geom_point(size = 2.6, alpha = 0.95) +
  scale_color_manual(values = cond_pal) +
  scale_x_discrete(labels = x_lab_map) +
  scale_y_continuous(
    breaks = seq(0, 50, by = 5),
    limits = c(0, 50),
    expand = c(0, 0)
  ) +
  labs(
    title = "Proportion of People with Conditions per Site (with Regional Overalls)",
    x = "Region and HDSS site ",
    y = "Proportion (%)",
    color = "Condition"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 15, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11, color = "black"),
    axis.text.y = element_text(size = 11, color = "black"),
    axis.title.x = element_text(size = 12, face = "bold", color = "black"),
    axis.title.y = element_text(size = 12, face = "bold", color = "black"),
    legend.title = element_text(size = 11, face = "bold", color = "black"),
    legend.text = element_text(size = 10, color = "black"),
    panel.grid.major = element_line(linewidth = 0.45),
    panel.grid.minor = element_blank()
  ) +
  guides(color = guide_legend(ncol = 1))  # 1 vertical column legend

print(proportion_plot)

# Save
output_file_path <- file.path(output_directory, "proportion_plot_with_regional_overalls.png")
ggsave(output_file_path, plot = proportion_plot, width = 12, height = 7, dpi = 300, bg = "white")





###### 
# Plots by Gender

# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of people in each site (hdss_name) and gender
# site_totals_gender <- master_dataset[, .N, by = .(hdss_name, gender)]
# 
# # Melt the data into long format for ggplot2, including gender
# condition_long <- melt(master_dataset[, .SD, by = .(hdss_name, gender), .SDcols = chronic_conditions],
#                        id.vars = c("hdss_name", "gender"), variable.name = "Condition", value.name = "Has_Condition")
# 
# # Calculate the proportion of people with the condition for each hdss_name, gender, and condition
# condition_summary_long <- condition_long[, .(Proportion = sum(Has_Condition == 1, na.rm = TRUE) / .N), 
#                                          by = .(hdss_name, gender, Condition)]
# 
# # Merge the site totals by gender to scale the proportion by the total number of people in that site and gender group
# condition_summary_long <- merge(condition_summary_long, site_totals_gender, by = c("hdss_name", "gender"))
# condition_summary_long[, Proportion := Proportion * 100]  # Convert to percentage
# 
# # Define custom breaks for the y-axis
# custom_breaks <- c(seq(0, 100, by = 5))
# 
# # Plot the data with facets for each condition and separate lines for gender
# proportion_plot <- ggplot(condition_summary_long, aes(x = hdss_name, y = Proportion, color = gender, group = gender)) +
#   geom_line(size = 1) +
#   geom_point(size = 2) +
#   theme_minimal() +
#   labs(title = "Proportion of People with Conditions per Site and Gender",
#        x = "HDSS Site",
#        y = "Proportion (%) of People with Condition") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         legend.title = element_text(size = 10),
#         legend.text = element_text(size = 8),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold")) +  # Center the title
#   scale_y_continuous(breaks = custom_breaks, expand = c(0, 0)) +  # Custom y-axis scale in percentage
#   facet_wrap(~ Condition, scales = "fixed") +  # Use fixed y-axis scale for all panels
#   scale_color_manual(values = c("blue", "red"), labels = c("Female", "Male"))  # Customize gender colors and labels
# 
# # Display the plot
# print(proportion_plot)
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_by_gender_plot_fixed_scale.png")
# ggsave(output_file_path, plot = proportion_plot, width = 12, height = 8, dpi = 300, bg = "white")


## With overalls


# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD", "Stroke")

# (Optional) output folder
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Ensure region exists (SAFE update join; avoids region.x/region.y)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[region_map, region := i.region, on = "hdss_name"]

stopifnot(!any(is.na(master_dataset$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
master_dataset[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Gender labels (match your plot: Female=blue, Male=red)
# -----------------------------
master_dataset[, gender_lab := fifelse(gender == 0, "Female",
                                       fifelse(gender == 1, "Male", NA_character_))]
master_dataset <- master_dataset[!is.na(gender_lab)]

# -----------------------------
# 2) Long format with region, hdss, gender
# -----------------------------
condition_long <- melt(
  master_dataset[, c("region", "hdss_name", "gender_lab", chronic_conditions), with = FALSE],
  id.vars = c("region", "hdss_name", "gender_lab"),
  variable.name = "Condition",
  value.name = "Has_Condition"
)

# -----------------------------
# 3) Site-level prevalence by gender (percent)
# -----------------------------
site_summary <- condition_long[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, hdss_name, gender_lab, Condition)
]

# -----------------------------
# 4) Region-level prevalence by gender (percent) -> inserted BEFORE sites
# -----------------------------
region_summary <- condition_long[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, gender_lab, Condition)
]
region_summary[, hdss_name := "Regional total"]

# Combine site + region totals
condition_summary_long <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 5) Ordering: Regional overall first, then sites within each region
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

condition_summary_long[hdss_order, site_order := i.site_order, on = "hdss_name"]
condition_summary_long[hdss_name == "Regional total", site_order := 0]

# X labels: HDSS name; regional totals shown as "{Region} Overall"
condition_summary_long[, x_label := as.character(hdss_name)]
condition_summary_long[hdss_name == "Regional total",
                       x_label := paste0(as.character(region), " Overall")]

# Unique key per region+label (avoids collisions across regions)
condition_summary_long[, x_key_chr := paste(region, x_label, sep = " | ")]

# Ordered x levels: by region, then site_order (Overall first)
x_levels_key <- condition_summary_long[
  , .(x_key_chr),
  by = .(region, site_order, x_label)
][order(region, site_order), unique(x_key_chr)]

condition_summary_long[, x_key := factor(x_key_chr, levels = x_levels_key)]

# Display only label text (strip "Region | ")
x_lab_map <- setNames(
  gsub("^.*\\|\\s*", "", levels(condition_summary_long$x_key)),
  levels(condition_summary_long$x_key)
)

# Vertical lines at each region overall (robust)
x_lookup <- unique(condition_summary_long[, .(x_key, hdss_name)])
x_lookup[, x_pos := as.numeric(x_key)]
vlines_overall <- x_lookup[hdss_name == "Regional total", x_pos]

# -----------------------------
# 6) Plot (facets by condition; gender lines; region overalls + grey separators)
# -----------------------------
custom_breaks <- seq(0, 55, by = 5)

proportion_plot <- ggplot(
  condition_summary_long,
  aes(x = x_key, y = Proportion, color = gender_lab, group = gender_lab)
) +
  geom_vline(xintercept = vlines_overall, colour = "grey40", linewidth = 0.8, alpha = 0.9) +
  geom_line(linewidth = 1.15, alpha = 0.95) +
  geom_point(size = 2.2, alpha = 0.95) +
  facet_wrap(~ Condition, scales = "fixed") +
  scale_x_discrete(labels = x_lab_map) +
  scale_y_continuous(breaks = custom_breaks, limits = c(0, 55), expand = c(0, 0)) +
  scale_color_manual(values = c("Female" = "blue", "Male" = "red")) +
  labs(
    title = "Proportion of People with Conditions per Site and Gender",
    x = "HDSS Site",
    y = "Proportion (%) of People with Condition",
    color = "gender"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9, color = "black"),
    axis.text.y = element_text(size = 9, color = "black"),
    axis.title.x = element_text(size = 11, face = "bold", color = "black"),
    axis.title.y = element_text(size = 11, face = "bold", color = "black"),
    strip.text = element_text(size = 10, face = "bold", color = "black"),
    legend.title = element_text(size = 10, face = "bold", color = "black"),
    legend.text = element_text(size = 9, color = "black"),
    panel.grid.minor = element_blank()
  )

print(proportion_plot)

# (Optional) Save
output_file_path <- file.path(output_directory, "proportion_plot_by_gender_with_regional_overalls.png")
ggsave(output_file_path, plot = proportion_plot, width = 14, height = 8, dpi = 300, bg = "white")









##########Plots by Age


# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of people in each site (hdss_name) and age_group
# site_totals_age <- master_dataset[, .N, by = .(hdss_name, age_group)]
# 
# # Melt the data into long format for ggplot2, including age_group
# condition_long <- melt(master_dataset[, .SD, by = .(hdss_name, age_group), .SDcols = chronic_conditions],
#                        id.vars = c("hdss_name", "age_group"), variable.name = "Condition", value.name = "Has_Condition")
# 
# # Calculate the proportion of people with the condition for each hdss_name, age_group, and condition
# condition_summary_long <- condition_long[, .(Proportion = sum(Has_Condition == 1, na.rm = TRUE) / .N), 
#                                          by = .(hdss_name, age_group, Condition)]
# 
# # Merge the site totals by age_group to scale the proportion by the total number of people in that site and age group
# condition_summary_long <- merge(condition_summary_long, site_totals_age, by = c("hdss_name", "age_group"))
# condition_summary_long[, Proportion := Proportion * 100]  # Convert to percentage
# 
# # Define custom breaks for the y-axis
# custom_breaks <- c(seq(0, 100, by = 5))
# 
# # Plot the data with facets for each condition and separate lines for age group
# proportion_plot <- ggplot(condition_summary_long, aes(x = hdss_name, y = Proportion, color = age_group, group = age_group)) +
#   geom_line(size = 1) +
#   geom_point(size = 2) +
#   theme_minimal() +
#   labs(title = "Proportion of People with Conditions per Site and Age Group",
#        x = "HDSS Site",
#        y = "Proportion (%) of People with Condition") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         legend.title = element_text(size = 10),
#         legend.text = element_text(size = 8),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold")) +  # Center the title
#   scale_y_continuous(breaks = custom_breaks, expand = c(0, 0)) +  # Custom y-axis scale in percentage
#   facet_wrap(~ Condition, scales = "fixed") +  # Use fixed y-axis scale for all panels
#   scale_color_manual(values = rainbow(length(unique(condition_summary_long$age_group))), name = "Age Group")  # Customize age group colors
# 
# # Display the plot
# print(proportion_plot)
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_by_age_plot_fixed_scale.png")
# ggsave(output_file_path, plot = proportion_plot, width = 12, height = 8, dpi = 300, bg = "white")



### With overalls


# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD", "Stroke")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Ensure region exists (SAFE update join; avoids region.x/region.y)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(master_dataset$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
master_dataset[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Ensure age_group is a clean factor (and drop NA)
# -----------------------------
master_dataset <- master_dataset[!is.na(age_group)]

age_levels <- c("0-14","15-49","50-64","65=>")
master_dataset[, age_group := factor(as.character(age_group), levels = age_levels)]

# -----------------------------
# 2) Long format with region, hdss, age_group
# -----------------------------
condition_long <- melt(
  master_dataset[, c("region","hdss_name","age_group", chronic_conditions), with = FALSE],
  id.vars = c("region","hdss_name","age_group"),
  variable.name = "Condition",
  value.name = "Has_Condition"
)

# -----------------------------
# 3) Site-level prevalence by age_group (percent)
# -----------------------------
site_summary <- condition_long[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, hdss_name, age_group, Condition)
]

# -----------------------------
# 4) Region-level prevalence by age_group (percent) -> inserted BEFORE sites
# -----------------------------
region_summary <- condition_long[
  , .(Proportion = 100 * sum(Has_Condition == 1, na.rm = TRUE) / .N),
  by = .(region, age_group, Condition)
]
region_summary[, hdss_name := "Regional total"]

# Combine site + region totals
condition_summary_long <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 5) Ordering: Regional overall first, then sites within each region
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

condition_summary_long[hdss_order, site_order := i.site_order, on = "hdss_name"]
condition_summary_long[hdss_name == "Regional total", site_order := 0]

# X labels: HDSS name; regional totals shown as "{Region} Overall"
condition_summary_long[, x_label := as.character(hdss_name)]
condition_summary_long[hdss_name == "Regional total",
                       x_label := paste0(as.character(region), " Overall")]

# Unique key per region+label (avoids collisions across regions)
condition_summary_long[, x_key_chr := paste(region, x_label, sep = " | ")]

# Ordered x levels: by region, then site_order (Overall first)
x_levels_key <- condition_summary_long[
  , .(x_key_chr),
  by = .(region, site_order, x_label)
][order(region, site_order), unique(x_key_chr)]

condition_summary_long[, x_key := factor(x_key_chr, levels = x_levels_key)]

# Display only label text (strip "Region | ")
x_lab_map <- setNames(
  gsub("^.*\\|\\s*", "", levels(condition_summary_long$x_key)),
  levels(condition_summary_long$x_key)
)

# Vertical lines at each region overall (robust)
x_lookup <- unique(condition_summary_long[, .(x_key, hdss_name)])
x_lookup[, x_pos := as.numeric(x_key)]
vlines_overall <- x_lookup[hdss_name == "Regional total", x_pos]

# -----------------------------
# 6) Colors for age groups (strong, readable)
# -----------------------------
age_pal <- c(
  "0-14"  = "#1B9E77",
  "15-49" = "#D95F02",
  "50-64" = "#7570B3",
  "65=>"  = "#E7298A"
)

# -----------------------------
# 7) Plot (facets by condition; age-group lines; region overalls + grey separators)
# -----------------------------
custom_breaks <- seq(0, 75, by = 5)

proportion_plot <- ggplot(
  condition_summary_long,
  aes(x = x_key, y = Proportion, color = age_group, group = age_group)
) +
  geom_vline(xintercept = vlines_overall, colour = "grey40", linewidth = 0.8, alpha = 0.9) +
  geom_line(linewidth = 1.15, alpha = 0.95) +
  geom_point(size = 2.2, alpha = 0.95) +
  facet_wrap(~ Condition, scales = "fixed") +
  scale_x_discrete(labels = x_lab_map) +
  scale_y_continuous(breaks = custom_breaks, limits = c(0, 80), expand = c(0, 0)) +
  scale_color_manual(values = age_pal, name = "Age Group") +
  labs(
    title = "Proportion of People with Conditions per Site and Age Group",
    x = "HDSS Site",
    y = "Proportion (%) of People with Condition"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", color = "black"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9, color = "black"),
    axis.text.y = element_text(size = 9, color = "black"),
    axis.title.x = element_text(size = 11, face = "bold", color = "black"),
    axis.title.y = element_text(size = 11, face = "bold", color = "black"),
    strip.text = element_text(size = 10, face = "bold", color = "black"),
    legend.title = element_text(size = 10, face = "bold", color = "black"),
    legend.text = element_text(size = 9, color = "black"),
    panel.grid.minor = element_blank()
  ) +
  guides(color = guide_legend(ncol = 1))  # vertical legend (saves space)

print(proportion_plot)

# Save
output_file_path <- file.path(output_directory, "proportion_by_age_plot_with_regional_overalls.png")
ggsave(output_file_path, plot = proportion_plot, width = 14, height = 8, dpi = 300, bg = "white")




############################
#Number of Chronic Conditions
##########################
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site
# site_totals <- master_dataset[, .N, by = hdss_name]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, number_of_conditions)]
# 
# # Merge the total population at each site
# condition_summary <- merge(condition_summary, site_totals, by = "hdss_name", suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Plot the stacked bar chart
# ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "stack") +  # Use stack position for a stacked plot
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked.png")
# ggsave(output_file_path, width = 10, height = 6, dpi = 300, bg = "white")


## With Overalls

# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD", "Stroke")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Work on a COPY (prevents cumulative filtering bugs)
# -----------------------------
dt <- copy(master_dataset)

# Ensure region exists (SAFE update join; avoids merge region.x/region.y)
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

if (!"region" %in% names(dt)) dt[, region := NA_character_]
dt[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(dt$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
dt[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Count chronic conditions per person + classify into 1 / 2 / 3+
# -----------------------------
dt[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]

dt[, number_of_conditions := fifelse(
  chronic_count == 1, "1 Condition",
  fifelse(chronic_count == 2, "2 Conditions",
          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions"))
)]

# Exclude "0 Conditions"
dt <- dt[number_of_conditions != "0 Conditions"]

# Keep consistent order for stacking + legend
cond_levels <- c("3+ Conditions", "2 Conditions", "1 Condition")  # bottom->top
dt[, number_of_conditions := factor(number_of_conditions, levels = cond_levels)]

# -----------------------------
# 2) Site-level counts
# -----------------------------
site_counts <- dt[, .(Count = .N), by = .(region, hdss_name, number_of_conditions)]

# Site totals (DENOMINATOR) computed from the same filtered dt
site_totals <- site_counts[, .(Total_N = sum(Count)), by = .(region, hdss_name)]
site_summary <- merge(site_counts, site_totals, by = c("region", "hdss_name"))
site_summary[, Proportion := 100 * Count / Total_N]

# -----------------------------
# 3) Region OVERALL bars (this fixes East Africa overall)
#    IMPORTANT: region total denominator is sum(Count) across categories
# -----------------------------
region_counts <- dt[, .(Count = .N), by = .(region, number_of_conditions)]
region_totals <- region_counts[, .(Total_N = sum(Count)), by = region]
region_summary <- merge(region_counts, region_totals, by = "region")
region_summary[, Proportion := 100 * Count / Total_N]
region_summary[, hdss_name := "Regional total"]

# Combine region overall + sites
condition_summary <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 4) Order x-axis: "{Region} Overall" first, then sites within each region
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

condition_summary[hdss_order, site_order := i.site_order, on = "hdss_name"]
condition_summary[hdss_name == "Regional total", site_order := 0]

# Labels: HDSS name; regional totals shown as "{Region} Overall"
condition_summary[, x_label := as.character(hdss_name)]
condition_summary[hdss_name == "Regional total",
                  x_label := paste0(as.character(region), " Overall")]

# Unique key per region+label
condition_summary[, x_key_chr := paste(region, x_label, sep = " | ")]

# Final x ordering by region then site_order
x_levels_key <- condition_summary[
  , .(x_key_chr),
  by = .(region, site_order, x_label)
][order(region, site_order), unique(x_key_chr)]

condition_summary[, x_key := factor(x_key_chr, levels = x_levels_key)]

# Axis labels only (strip "Region | ")
x_lab_map <- setNames(
  gsub("^.*\\|\\s*", "", levels(condition_summary$x_key)),
  levels(condition_summary$x_key)
)

# Vertical lines at each regional overall
x_lookup <- unique(condition_summary[, .(x_key, hdss_name)])
x_lookup[, x_pos := as.numeric(x_key)]
vlines_overall <- x_lookup[hdss_name == "Regional total", x_pos]

# -----------------------------
# 5) Darker fill colors + right reversed axis
# -----------------------------
fill_pal <- c(
  "1 Condition"   = "#0B2C9D",  # dark blue
  "2 Conditions"  = "#0B6B2A",  # dark green
  "3+ Conditions" = "#8B0000"   # dark red
)

p <- ggplot(condition_summary, aes(x = x_key, y = Proportion, fill = number_of_conditions)) +
  geom_vline(xintercept = vlines_overall, colour = "grey40", linewidth = 0.8, alpha = 0.9) +
  geom_bar(stat = "identity", position = "stack") +
  geom_hline(
    yintercept = c(25, 50, 75),
    colour = "black",
    linewidth = 0.6,
    linetype = "dashed",
    alpha = 1
  ) +
  scale_x_discrete(labels = x_lab_map) +
  scale_fill_manual(values = fill_pal, name = "conditions") +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 25),
    expand = c(0, 0),
    sec.axis = sec_axis(~ 100 - ., breaks = seq(0, 100, by = 25), name = NULL)
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Proportion of people with multimorbidity per HDSS Site",
    x = "HDSS Site",
    y = "Proportion (%)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    axis.title.x = element_text(face = "bold", color = "black"),
    axis.title.y = element_text(face = "bold", color = "black"),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", color = "black"),
    legend.title = element_text(face = "bold", color = "black"),
    legend.text = element_text(color = "black"),
    panel.grid.minor = element_blank()
  )

print(p)

# Save
output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_with_regional_overalls.png")
ggsave(output_file_path, plot = p, width = 12, height = 6.5, dpi = 300, bg = "white")




###########
#Panel bars
###########
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site
# site_totals <- master_dataset[, .N, by = hdss_name]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, number_of_conditions)]
# 
# # Merge the total population at each site
# condition_summary <- merge(condition_summary, site_totals, by = "hdss_name", suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define a color palette for the 7 HDSS sites
# hdss_colors <- c("Agincourt" = "blue", "AHRI" = "green", "DIMAMO" = "red", 
#                  "Karongo" = "purple", "Siaya HDSS" = "orange", "Harar" = "pink", "Kersa" = "brown")
# 
# # Plot panel bar chart with stacked vertical panels and consistent scales
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = hdss_name)) +
#   geom_bar(stat = "identity", position = "dodge") +  # Use dodge position for separated bars
#   facet_wrap(~ number_of_conditions, ncol = 1) +  # Stack the panels vertically with same scales
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#         strip.text = element_text(size = 12, face = "bold")) +  # Customize panel titles
#   scale_fill_manual(values = hdss_colors)  # Use the defined color palette
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_panel_same_scale.png")
# ggsave(output_file_path, plot = plot, width = 10, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)



# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site
# site_totals <- master_dataset[, .N, by = hdss_name]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, number_of_conditions)]
# 
# # Merge the total population at each site
# condition_summary <- merge(condition_summary, site_totals, by = "hdss_name", suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define colors for each number of conditions
# condition_colors <- c("1 Condition" = "red", "2 Conditions" = "green", "3+ Conditions" = "blue")
# 
# # Plot with bars for each condition category (1, 2, 3+), side by side within each HDSS site
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +  # Dodge position for separated bars
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site",
#        x = "HDSS Site",
#        y = "Proportion (%) of People",
#        fill = "Number of Conditions") +  # Add legend title
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#         legend.title = element_text(size = 12, face = "bold"),
#         legend.text = element_text(size = 10)) +  # Customize legend
#   scale_fill_manual(values = condition_colors)  # Set colors for each condition
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_dodged_bars.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)





##############################
#NOC By Covid and Pre Covid
###############################
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
#                         "Asthma", "Epilepsy", "Cancer", "COPD",
#                         "Dimentia", "KD", "LD")
# 
# # Create a new grouping variable for year of death (yod) periods
# master_dataset[, period := fifelse(yod %in% c(2018, 2019), "Pre_Covid",
#                                    fifelse(yod %in% c(2020, 2021), "Covid", NA_character_))]
# 
# # Remove rows where period is NA (yod outside the range)
# master_dataset <- master_dataset[!is.na(period)]
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions",
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# master_dataset[, period := factor(period, levels = c("Pre_Covid", "Covid"))]
# 
# # Calculate the total number of people in each site and period
# site_totals <- master_dataset[, .N, by = .(hdss_name, period)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and period
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, period, number_of_conditions)]
# 
# # Merge the total population at each site and period
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "period"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Plot the stacked bar chart with side-by-side periods (Pre_Covid and Covid) for each HDSS
# ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = position_stack(), width = 0.4) +  # Stack within each period
#   facet_wrap(~ period) +  # Display Pre_Covid and Covid side by side
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (Pre_Covid vs Covid)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_period_side_by_side.png")
# ggsave(output_file_path, width = 12, height = 8, dpi = 300, bg = "white")



#### With Overalls


# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Period
# -----------------------------
master_dataset[, period := fifelse(
  yod %in% c(2018, 2019), "Pre_Covid",
  fifelse(yod %in% c(2020, 2021), "Covid", NA_character_)
)]
master_dataset <- master_dataset[!is.na(period)]
master_dataset[, period := factor(period, levels = c("Pre_Covid", "Covid"))]

# -----------------------------
# Count conditions
# -----------------------------
master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE),
               .SDcols = chronic_conditions]

master_dataset[, number_of_conditions := fifelse(
  chronic_count == 1, "1 Condition",
  fifelse(chronic_count == 2, "2 Conditions",
          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions"))
)]
master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]

# STACK ORDER (bottom → top)
master_dataset[, number_of_conditions := factor(
  number_of_conditions,
  levels = c("1 Condition", "2 Conditions", "3+ Conditions")
)]

# -----------------------------
# Site + region summaries
# -----------------------------
site_totals <- master_dataset[, .N, by = .(region, hdss_name, period)]
setnames(site_totals, "N", "Denom")

region_totals <- master_dataset[, .N, by = .(region, period)]
setnames(region_totals, "N", "Denom")
region_totals[, hdss_name := "Regional total"]

site_counts <- master_dataset[, .N, by = .(region, hdss_name, period, number_of_conditions)]
setnames(site_counts, "N", "Count")

region_counts <- master_dataset[, .N, by = .(region, period, number_of_conditions)]
setnames(region_counts, "N", "Count")
region_counts[, hdss_name := "Regional total"]

site_summary   <- merge(site_counts,   site_totals,   by = c("region","hdss_name","period"))
region_summary <- merge(region_counts, region_totals, by = c("region","hdss_name","period"))

site_summary[,   Proportion := 100 * Count / Denom]
region_summary[, Proportion := 100 * Count / Denom]

dt <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# X ordering
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

dt[hdss_order, site_order := i.site_order, on = "hdss_name"]
dt[hdss_name == "Regional total", site_order := 0]

dt[, x_label := ifelse(
  hdss_name == "Regional total",
  paste0(region, " Overall"),
  hdss_name
)]

# IMPORTANT: create x_key levels deterministically
lvl_dt <- unique(dt[, .(region, site_order, x_label)])
setorder(lvl_dt, region, site_order)
x_levels <- lvl_dt[, paste(region, x_label, sep = " | ")]

dt[, x_key := factor(paste(region, x_label, sep = " | "), levels = x_levels)]
dt[, x_pos := as.numeric(x_key)]

# -----------------------------
# Bar geometry (stack + dodge)
# -----------------------------
bar_width   <- 0.36
dodge_shift <- 0.22

dt[, x_center := x_pos + ifelse(period == "Pre_Covid", -dodge_shift, dodge_shift)]
setorder(dt, region, x_pos, period, number_of_conditions)

dt[, ymin := shift(cumsum(Proportion), fill = 0), by = .(x_key, period)]
dt[, ymax := cumsum(Proportion), by = .(x_key, period)]
dt[, xmin := x_center - bar_width/2]
dt[, xmax := x_center + bar_width/2]

# -----------------------------
# COLOURS (dark = Pre, light = Covid)
# -----------------------------
fill_cols_pre <- c(
  "1 Condition"   = "#0B2C9D",  # dark blue
  "2 Conditions"  = "#0B6B2A",  # dark green
  "3+ Conditions" = "#8B0000"   # dark red
)

fill_cols_covid <- c(
  "1 Condition"   = "#6BAED6",
  "2 Conditions"  = "#74C476",
  "3+ Conditions" = "#FC9272"
)

dt[, fill_key := paste(number_of_conditions, period, sep = "_")]

# FIXED: build fill map with setNames (no paste0() on the LHS)
fill_map <- c(
  setNames(unname(fill_cols_pre),   paste0(names(fill_cols_pre),   "_Pre_Covid")),
  setNames(unname(fill_cols_covid), paste0(names(fill_cols_covid), "_Covid"))
)

fill_breaks <- c(
  "1 Condition_Pre_Covid","2 Conditions_Pre_Covid","3+ Conditions_Pre_Covid",
  "1 Condition_Covid","2 Conditions_Covid","3+ Conditions_Covid"
)

fill_labels <- c(
  "1 Condition_Pre_Covid"   = "1 Condition (Pre-Covid)",
  "2 Conditions_Pre_Covid"  = "2 Conditions (Pre-Covid)",
  "3+ Conditions_Pre_Covid" = "3+ Conditions (Pre-Covid)",
  "1 Condition_Covid"       = "1 Condition (Covid)",
  "2 Conditions_Covid"      = "2 Conditions (Covid)",
  "3+ Conditions_Covid"     = "3+ Conditions (Covid)"
)

# -----------------------------
# Horizontal lines (ON TOP)
# -----------------------------
hline_dt <- data.table(y = c(25, 50, 75))

# -----------------------------
# Covid frames + LEGEND ENTRY for the dashed frame
# -----------------------------
covid_frames <- unique(
  dt[period == "Covid", .(xmin, xmax, ymin = 0, ymax = 100), by = x_key]
)
covid_frames[, frame_legend := "Covid bars"]  # <-- legend label

# -----------------------------
# Plot
# -----------------------------
p <- ggplot() +
  
  # stacked bars
  geom_rect(
    data = dt,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill_key),
    colour = "grey15",
    linewidth = 0.3
  ) +
  
  # Covid dashed frames (mapped so it appears in legend)
  geom_rect(
    data = covid_frames,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
        linetype = frame_legend),
    fill = NA,
    colour = "black",
    linewidth = 1.15
  ) +
  
  # Horizontal reference lines ON TOP
  geom_hline(
    data = hline_dt,
    aes(yintercept = y),
    linewidth = 0.9,
    linetype = "dashed",
    colour = "grey40"
  ) +
  
  # Fill legend (conditions x period)
  scale_fill_manual(
    name   = "Number of conditions",
    values = fill_map,
    breaks = fill_breaks,
    labels = fill_labels
  ) +
  
  # Frame legend (dashed box)
  scale_linetype_manual(
    name   = NULL,  # no title (you can set a title if you want)
    values = c("Covid bars" = "22")
  ) +
  
  # axes
  scale_x_continuous(
    breaks = unique(dt$x_pos),
    labels = gsub("^.*\\|\\s*", "", levels(dt$x_key)),
    expand = c(0.01, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    sec.axis = sec_axis(~ 100 - ., name = NULL)  # right axis reversed, no title
  ) +
  
  # Legends: keep both, make the frame key look like a rectangle
  guides(
    fill = guide_legend(order = 1),
    linetype = guide_legend(
      order = 2,
      override.aes = list(fill = NA, colour = "black", linewidth = 1.25)
    )
  ) +
  
  theme_minimal() +
  labs(
    title = "Proportion of multimorbidity per HDSS site (Pre-Covid vs Covid)",
    x = "HDSS Site",
    y = "Proportion (%)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_text(face = "bold")
  )

print(p)

ggsave(
  file.path(output_directory,
            "proportion_conditions_per_site_pre_vs_covid_regional_overall_FINAL.png"),
  p, width = 13, height = 8, dpi = 300, bg = "white"
)




# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Create a new grouping variable for year of death (yod) periods
# master_dataset[, period := fifelse(yod %in% c(2018, 2019), "Pre_Covid", 
#                                    fifelse(yod %in% c(2020, 2021), "Covid", NA_character_))]
# 
# # Remove rows where period is NA (yod outside the range)
# master_dataset <- master_dataset[!is.na(period)]
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# master_dataset[, period := factor(period, levels = c("Pre_Covid", "Covid"))]
# 
# # Calculate the total number of people in each site and period
# site_totals <- master_dataset[, .N, by = .(hdss_name, period)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and period
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, period, number_of_conditions)]
# 
# # Merge the total population at each site and period
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "period"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define colors for each number of conditions
# condition_colors <- c("1 Condition" = "red", "2 Conditions" = "green", "3+ Conditions" = "blue")
# 
# # Plot the side-by-side bar chart with separate bars for Pre_Covid and Covid within each HDSS
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +  # Side-by-side bars within each HDSS
#   facet_wrap(~ period, ncol = 1) +  # Separate panels for each period (stacked vertically)
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (Pre_Covid vs Covid)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People",
#        fill = "Number of Conditions") +  # Add legend for condition colors
#   scale_fill_manual(values = condition_colors) +  # Set colors for each condition
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_side_by_side_period.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)




# ########
# #vertical panel
# #######
# 
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
#                         "Asthma", "Epilepsy", "Cancer", "COPD",
#                         "Dimentia", "KD", "LD")
# 
# # Create a new grouping variable for year of death (yod) periods
# master_dataset[, period := fifelse(yod %in% c(2018, 2019), "Pre_Covid",
#                                    fifelse(yod %in% c(2020, 2021), "Covid", NA_character_))]
# 
# # Remove rows where period is NA (yod outside the range)
# master_dataset <- master_dataset[!is.na(period)]
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions",
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# master_dataset[, period := factor(period, levels = c("Pre_Covid", "Covid"))]
# 
# # Calculate the total number of people in each site and period
# site_totals <- master_dataset[, .N, by = .(hdss_name, period)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and period
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, period, number_of_conditions)]
# 
# # Merge the total population at each site and period
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "period"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define a color palette for the 3 number_of_conditions categories
# condition_colors <- c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")
# 
# # Plot the panel bar chart with stacked vertical panels for Pre_Covid and Covid periods
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "dodge", width = 0.6) +  # Use dodge position to separate bars
#   facet_wrap(~ period, ncol = 1) +  # Stack panels vertically for Pre_Covid and Covid
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (Pre_Covid vs Covid)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#         strip.text = element_text(size = 12, face = "bold")) +  # Customize panel titles
#   scale_fill_manual(values = condition_colors)  # Use the defined color palette
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_panel_stacked_period.png")
# ggsave(output_file_path, plot = plot, width = 10, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)



#######################
#by gender
######################

# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
#                         "Asthma", "Epilepsy", "Cancer", "COPD",
#                         "Dimentia", "KD", "LD")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions",
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and gender
# site_totals <- master_dataset[, .N, by = .(hdss_name, gender)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and gender
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, gender, number_of_conditions)]
# 
# # Merge the total population at each site and gender
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "gender"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Plot the stacked bar chart, grouped by gender (side by side for Male and Female for each HDSS)
# ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "stack", width = 0.8) +  # Use stack to sum up to 100% for each gender
#   facet_wrap(~ gender) +  # Display Male and Female side by side within each HDSS
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Gender)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_by_gender.png")
# ggsave(output_file_path, width = 12, height = 8, dpi = 300, bg = "white")


# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Ensure region exists (SAFE update join)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(master_dataset$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
master_dataset[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Gender recode (0=Female, 1=Male)
# -----------------------------
master_dataset[, gender_lab := fifelse(gender == 0, "Female",
                                       fifelse(gender == 1, "Male", NA_character_))]
master_dataset <- master_dataset[!is.na(gender_lab)]
master_dataset[, gender_lab := factor(gender_lab, levels = c("Female","Male"))]

# -----------------------------
# 2) Count conditions
# -----------------------------
master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE),
               .SDcols = chronic_conditions]

master_dataset[, number_of_conditions := fifelse(
  chronic_count == 1, "1 Condition",
  fifelse(chronic_count == 2, "2 Conditions",
          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions"))
)]
master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]

# STACK ORDER bottom -> top
master_dataset[, number_of_conditions := factor(
  number_of_conditions,
  levels = c("1 Condition", "2 Conditions", "3+ Conditions")
)]

# -----------------------------
# 3) Site + region summaries (by gender)
# -----------------------------
site_totals <- master_dataset[, .N, by = .(region, hdss_name, gender_lab)]
setnames(site_totals, "N", "Denom")

region_totals <- master_dataset[, .N, by = .(region, gender_lab)]
setnames(region_totals, "N", "Denom")
region_totals[, hdss_name := "Regional total"]

site_counts <- master_dataset[, .N, by = .(region, hdss_name, gender_lab, number_of_conditions)]
setnames(site_counts, "N", "Count")

region_counts <- master_dataset[, .N, by = .(region, gender_lab, number_of_conditions)]
setnames(region_counts, "N", "Count")
region_counts[, hdss_name := "Regional total"]

site_summary   <- merge(site_counts,   site_totals,   by = c("region","hdss_name","gender_lab"))
region_summary <- merge(region_counts, region_totals, by = c("region","hdss_name","gender_lab"))

site_summary[,   Proportion := 100 * Count / Denom]
region_summary[, Proportion := 100 * Count / Denom]

dt <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 4) X ordering: "{Region} Overall" then sites within region
# -----------------------------
hdss_order <- data.table(
  hdss_name = c("Agincourt","AHRI","DIMAMO","Karonga",
                "Siaya","Harar","Haramaya","Kersa",
                "Nanoro","Dhaka",
                "Chakaria","Matlab")
)
hdss_order[, site_order := .I]

dt[hdss_order, site_order := i.site_order, on = "hdss_name"]
dt[hdss_name == "Regional total", site_order := 0]

dt[, x_label := ifelse(
  hdss_name == "Regional total",
  paste0(region, " Overall"),
  hdss_name
)]

lvl_dt <- unique(dt[, .(region, site_order, x_label)])
setorder(lvl_dt, region, site_order)
x_levels <- lvl_dt[, paste(region, x_label, sep = " | ")]

dt[, x_key := factor(paste(region, x_label, sep = " | "), levels = x_levels)]
dt[, x_pos := as.numeric(x_key)]

# -----------------------------
# 5) Bar geometry: STACK + DODGE by gender (side-by-side within each x)
# -----------------------------
bar_width   <- 0.36
dodge_shift <- 0.22  # Female left, Male right

dt[, x_center := x_pos + ifelse(gender_lab == "Female", -dodge_shift, dodge_shift)]
setorder(dt, region, x_pos, gender_lab, number_of_conditions)

dt[, ymin := shift(cumsum(Proportion), fill = 0), by = .(x_key, gender_lab)]
dt[, ymax := cumsum(Proportion), by = .(x_key, gender_lab)]
dt[, xmin := x_center - bar_width/2]
dt[, xmax := x_center + bar_width/2]

# -----------------------------
# 6) COLOURS: dark (Female) vs light (Male) + legend note for Male dashed frame
# -----------------------------
fill_cols_female <- c(
  "1 Condition"   = "#08306B",
  "2 Conditions"  = "#006D2C",
  "3+ Conditions" = "#99000D"
)
fill_cols_male <- c(
  "1 Condition"   = "#6BAED6",
  "2 Conditions"  = "#74C476",
  "3+ Conditions" = "#FC9272"
)

dt[, fill_key := paste(number_of_conditions, gender_lab, sep = "_")]

fill_map <- c(
  setNames(unname(fill_cols_female), paste0(names(fill_cols_female), "_Female")),
  setNames(unname(fill_cols_male),   paste0(names(fill_cols_male),   "_Male"))
)

fill_breaks <- c(
  "1 Condition_Female","2 Conditions_Female","3+ Conditions_Female",
  "1 Condition_Male","2 Conditions_Male","3+ Conditions_Male"
)

fill_labels <- c(
  "1 Condition_Female"   = "1 Condition (Female)",
  "2 Conditions_Female"  = "2 Conditions (Female)",
  "3+ Conditions_Female" = "3+ Conditions (Female)",
  "1 Condition_Male"     = "1 Condition (Male)",
  "2 Conditions_Male"    = "2 Conditions (Male)",
  "3+ Conditions_Male"   = "3+ Conditions (Male)"
)

# Male frames (dashed) + legend entry
male_frames <- unique(
  dt[gender_lab == "Male", .(xmin, xmax, ymin = 0, ymax = 100), by = x_key]
)
male_frames[, frame_legend := "Male bars"]

# Horizontal lines ON TOP
hline_dt <- data.table(y = c(25, 50, 75))

# -----------------------------
# 7) Plot (same “style” as before)
# -----------------------------
p <- ggplot() +
  
  # stacked bars (manual rects)
  geom_rect(
    data = dt,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill_key),
    colour = "grey15",
    linewidth = 0.3
  ) +
  
  # Male dashed frames (more visible) + in legend
  geom_rect(
    data = male_frames,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, linetype = frame_legend),
    fill = NA,
    colour = "black",
    linewidth = 1.15
  ) +
  
  # Horizontal lines on top of bars
  geom_hline(
    data = hline_dt,
    aes(yintercept = y),
    linewidth = 0.9,
    linetype = "dashed",
    colour = "grey20"
  ) +
  
  # Fill legend (conditions x gender)
  scale_fill_manual(
    name   = "Number of conditions",
    values = fill_map,
    breaks = fill_breaks,
    labels = fill_labels
  ) +
  
  # Frame legend (dashed box note)
  scale_linetype_manual(
    name   = NULL,
    values = c("Male bars" = "22")
  ) +
  
  scale_x_continuous(
    breaks = unique(dt$x_pos),
    labels = gsub("^.*\\|\\s*", "", levels(dt$x_key)),
    expand = c(0.01, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    sec.axis = sec_axis(~ 100 - ., name = NULL)  # right axis reversed, no title
  ) +
  
  guides(
    fill = guide_legend(order = 1),
    linetype = guide_legend(
      order = 2,
      override.aes = list(fill = NA, colour = "black", linewidth = 1.25)
    )
  ) +
  
  theme_minimal() +
  labs(
    title = "Proportion of multimorbidity per HDSS Site (by sex)",
    x = "HDSS Site",
    y = "Proportion (%) of People"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_text(face = "bold")
  )

print(p)

ggsave(
  file.path(output_directory, "proportion_conditions_per_site_stacked_by_gender_regional_overall_FINAL.png"),
  p, width = 13, height = 8, dpi = 300, bg = "white"
)




# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and gender
# site_totals <- master_dataset[, .N, by = .(hdss_name, gender)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and gender
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, gender, number_of_conditions)]
# 
# # Merge the total population at each site and gender
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "gender"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define colors for each condition
# condition_colors <- c("1 Condition" = "red", "2 Conditions" = "green", "3+ Conditions" = "blue")
# 
# # Plot with side-by-side bars for each gender within each HDSS site
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +  # Side-by-side bars for gender within each HDSS
#   facet_wrap(~ gender) +  # Separate panels for each gender
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Gender)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People",
#        fill = "Number of Conditions") +  # Add legend for condition colors
#   scale_fill_manual(values = condition_colors) +  # Set colors for each condition
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_side_by_side_by_gender.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)



##############
#Panel graph
##############
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and gender
# site_totals <- master_dataset[, .N, by = .(hdss_name, gender)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and gender
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, gender, number_of_conditions)]
# 
# # Merge the total population at each site and gender
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "gender"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define a color palette for conditions
# condition_colors <- c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")
# 
# # Plot the panel bar chart for both genders, with 3 conditions stacked for each gender
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "dodge", width = 0.8) +  # Use dodge position for separated bars
#   facet_grid(number_of_conditions ~ gender) +  # Create separate grids for Male and Female, and stack the conditions vertically within each
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Gender)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = condition_colors) +  # Use the defined color palette
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#         strip.text = element_text(size = 12, face = "bold"))  # Customize panel titles
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_by_gender_and_condition.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)
# 


#####################
# By age
####################

# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
#                         "Asthma", "Epilepsy", "Cancer", "COPD",
#                         "Dimentia", "KD", "LD")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions",
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and age group
# site_totals <- master_dataset[, .N, by = .(hdss_name, age_group)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and age group
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, age_group, number_of_conditions)]
# 
# # Merge the total population at each site and age group
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "age_group"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Plot the stacked bar chart, grouped by age group
# ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "stack", width = 0.8) +  # Use stack to sum up to 100% for each age group
#   facet_wrap(~ age_group) +  # Display bars side by side by age group within each HDSS
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Age Group)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_by_age_group.png")
# ggsave(output_file_path, width = 12, height = 8, dpi = 300, bg = "white")
# 
# 
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and age group
# site_totals <- master_dataset[, .N, by = .(hdss_name, age_group)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and age group
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, age_group, number_of_conditions)]
# 
# # Merge the total population at each site and age group
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "age_group"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define colors for each condition
# condition_colors <- c("1 Condition" = "red", "2 Conditions" = "green", "3+ Conditions" = "blue")
# 
# # Plot with side-by-side bars for each age group within each HDSS site
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +  # Side-by-side bars for age group within each HDSS
#   facet_wrap(~ age_group, ncol = 1) +  # Stack the age group panels vertically
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Age Group)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People",
#        fill = "Number of Conditions") +  # Add legend for condition colors
#   scale_fill_manual(values = condition_colors) +  # Set colors for each condition
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_side_by_side_by_age_group.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)
# 



# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# 0) Ensure region exists (SAFE update join)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro", "Dhaka",
                "Chakaria", "Matlab"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             rep("West Africa", 1),
             rep("South Asia", 3))
)

if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(master_dataset$region)))

region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
master_dataset[, region := factor(region, levels = region_levels)]

# -----------------------------
# 1) Count conditions
# -----------------------------
master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE),
               .SDcols = chronic_conditions]

master_dataset[, number_of_conditions := fifelse(
  chronic_count == 1, "1 Condition",
  fifelse(chronic_count == 2, "2 Conditions",
          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions"))
)]

# Exclude 0 conditions
master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]

# STACK ORDER (bottom -> top): 1 then 2 then 3+
master_dataset[, number_of_conditions := factor(
  number_of_conditions,
  levels = c("1 Condition", "2 Conditions", "3+ Conditions")
)]

# -----------------------------
# 2) Site + regional overalls (by age group)
# -----------------------------
site_totals <- master_dataset[, .N, by = .(region, hdss_name, age_group)]
setnames(site_totals, "N", "Denom")

region_totals <- master_dataset[, .N, by = .(region, age_group)]
setnames(region_totals, "N", "Denom")
region_totals[, hdss_name := "Regional total"]

site_counts <- master_dataset[, .N, by = .(region, hdss_name, age_group, number_of_conditions)]
setnames(site_counts, "N", "Count")

region_counts <- master_dataset[, .N, by = .(region, age_group, number_of_conditions)]
setnames(region_counts, "N", "Count")
region_counts[, hdss_name := "Regional total"]

site_summary <- merge(site_counts, site_totals, by = c("region","hdss_name","age_group"))
site_summary[, Proportion := 100 * Count / Denom]

region_summary <- merge(region_counts, region_totals, by = c("region","hdss_name","age_group"))
region_summary[, Proportion := 100 * Count / Denom]

dt <- rbindlist(list(region_summary, site_summary), use.names = TRUE, fill = TRUE)

# -----------------------------
# 3) X ordering: Region overall then sites WITHIN that region (fixed)
# -----------------------------
# IMPORTANT: order is specified WITHIN each region (as you had before)
hdss_order_by_region <- data.table(
  region = rep(c("Southern Africa","East Africa","West Africa","South Asia"),
               times = c(4,4,1,3)),
  hdss_name = c(
    # Southern Africa
    "Agincourt","AHRI", "DIMAMO","Karonga",
    # East Africa
    "Siaya","Harar","Haramaya","Kersa",
    # West Africa
    "Nanoro",
    # South Asia
    "Dhaka", "Chakaria","Matlab"
  )
)
hdss_order_by_region[, site_order := .I, by = region]

# assign site_order per region (overall gets 0 in each region)
dt[hdss_order_by_region, site_order := i.site_order, on = .(region, hdss_name)]
dt[hdss_name == "Regional total", site_order := 0]

# labels: "{Region} Overall" then HDSS
dt[, x_label := fifelse(
  hdss_name == "Regional total",
  paste0(as.character(region), " Overall"),
  hdss_name
)]

# build x levels: region -> (overall first) -> sites in that region
lvl_dt <- unique(dt[, .(region, site_order, x_label)])
setorder(lvl_dt, region, site_order)

x_levels <- lvl_dt[, paste(region, x_label, sep = " | ")]
dt[, x_key := factor(paste(region, x_label, sep = " | "), levels = x_levels)]
dt[, x_pos := as.numeric(x_key)]

# -----------------------------
# 4) Manual rectangles so hlines sit ON TOP
# -----------------------------
bar_width <- 0.80

setorder(dt, region, site_order, age_group, number_of_conditions)
dt[, ymin := shift(cumsum(Proportion), fill = 0), by = .(x_key, age_group)]
dt[, ymax := cumsum(Proportion), by = .(x_key, age_group)]
dt[, xmin := x_pos - bar_width/2]
dt[, xmax := x_pos + bar_width/2]

hline_dt <- data.table(y = c(25, 50, 75))

# -----------------------------
# 5) Darker fills
# -----------------------------
fill_cols <- c(
  "1 Condition"   = "#0B2C9D",
  "2 Conditions"  = "#0B6B2A",
  "3+ Conditions" = "#8B0000"
)

# -----------------------------
# 6) Plot
# -----------------------------
p <- ggplot() +
  
  geom_rect(
    data = dt,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = number_of_conditions),
    colour = "grey15",
    linewidth = 0.25
  ) +
  
  # Horizontal reference lines ON TOP
  geom_hline(
    data = hline_dt,
    aes(yintercept = y),
    linewidth = 0.9,
    linetype = "dashed",
    colour = "grey20"
  ) +
  
  facet_wrap(~ age_group) +
  
  scale_fill_manual(values = fill_cols) +
  
  scale_x_continuous(
    breaks = unique(dt$x_pos),
    labels = gsub("^.*\\|\\s*", "", levels(dt$x_key)),
    expand = c(0.01, 0)
  ) +
  
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    sec.axis = sec_axis(~ 100 - ., name = NULL)
  ) +
  
  theme_minimal() +
  labs(
    title = "Proportion of multimorbidity per HDSS Site (by Age Group)",
    x = "HDSS Site",
    y = "Proportion (%)",
    fill = "number of conditions"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.title = element_text(face = "bold")
  )

print(p)

ggsave(
  file.path(output_directory, "proportion_conditions_per_site_stacked_by_age_group_regional_overall_FINAL.png"),
  p, width = 13, height = 8, dpi = 300, bg = "white"
)















#########
#Stacked Panel
########

# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD")
# 
# # Calculate the total number of chronic conditions for each person
# master_dataset[, chronic_count := rowSums(.SD == 1, na.rm = TRUE), .SDcols = chronic_conditions]
# 
# # Categorize the number of chronic conditions into 1, 2, or 3+
# master_dataset[, number_of_conditions := fifelse(chronic_count == 1, "1 Condition",
#                                                  fifelse(chronic_count == 2, "2 Conditions", 
#                                                          fifelse(chronic_count >= 3, "3+ Conditions", "0 Conditions")))]
# 
# # Exclude "0 Conditions" from the dataset
# master_dataset <- master_dataset[number_of_conditions != "0 Conditions"]
# 
# # Calculate the total number of people in each site and age group
# site_totals <- master_dataset[, .N, by = .(hdss_name, age_group)]
# 
# # Calculate the number of people in each number_of_conditions category per hdss_name and age group
# condition_summary <- master_dataset[, .(Count = .N), by = .(hdss_name, age_group, number_of_conditions)]
# 
# # Merge the total population at each site and age group
# condition_summary <- merge(condition_summary, site_totals, by = c("hdss_name", "age_group"), suffixes = c("_count", "_total"))
# 
# # Calculate the proportion for each number_of_conditions category
# condition_summary[, Proportion := round((Count / N) * 100, 2)]
# 
# # Define a color palette for conditions
# condition_colors <- c("1 Condition" = "blue", "2 Conditions" = "green", "3+ Conditions" = "red")
# 
# # Plot the panel bar chart for all age groups, with 3 conditions stacked for each age group
# plot <- ggplot(condition_summary, aes(x = hdss_name, y = Proportion, fill = number_of_conditions)) +
#   geom_bar(stat = "identity", position = "dodge", width = 0.8) +  # Use dodge position for separated bars
#   facet_grid(number_of_conditions ~ age_group) +  # Create separate grids for age groups, and stack the conditions vertically within each
#   theme_minimal() +
#   labs(title = "Proportion of People with 1, 2, or 3+ Chronic Conditions per HDSS Site (by Age Group)",
#        x = "HDSS Site",
#        y = "Proportion (%) of People") +
#   scale_fill_manual(values = condition_colors) +  # Use the defined color palette
#   theme(axis.text.x = element_text(angle = 45, hjust = 1),
#         plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
#         strip.text = element_text(size = 12, face = "bold"))  # Customize panel titles
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Save the plot as a PNG image in the 'Plots' folder
# output_file_path <- file.path(output_directory, "proportion_conditions_per_site_stacked_by_age_and_condition.png")
# ggsave(output_file_path, plot = plot, width = 12, height = 8, dpi = 300, bg = "white")
# 
# # Print the plot to view it
# print(plot)
# 







###########################
#Upset Plots
###########################

# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Convert the disease combination data into a format suitable for UpSet plots
# # Each disease gets its own binary column (1 if present, 0 if absent)
# upset_data <- master_dataset[, (chronic_conditions) := lapply(.SD, as.integer), .SDcols = chronic_conditions]
# 
# # Create the folder 'Plots' in 'Results' if it doesn't exist
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Loop through each HDSS site and generate the UpSet plots
# hdss_sites <- unique(upset_data$hdss_name)
# 
# for (hdss in hdss_sites) {
#   
#   # Filter the data for the specific HDSS site
#   hdss_data <- upset_data[hdss_name == hdss, ..chronic_conditions]
#   
#   # Create an UpSet plot
#   upset_plot <- upset(hdss_data, sets = chronic_conditions, 
#                       main.bar.color = "steelblue", sets.bar.color = "darkgreen", 
#                       keep.order = TRUE, order.by = "freq", 
#                       mainbar.y.label = "Disease Combination Intersections", 
#                       sets.x.label = "Disease Frequency", 
#                       text.scale = c(2, 1.5, 1, 1, 1, 2))
#   
#   # Convert the UpSet plot to a ggplot object to add the HDSS name as a title
#   plot_gg <- ggplotify::as.ggplot(upset_plot) + 
#     ggtitle(hdss) +  # Add the HDSS name as the title
#     theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))  # Center the title
#   
#   # Save each plot as an image
#   output_file_path <- file.path(output_directory, paste0("UpSet_Plot_", hdss, ".png"))
#   
#   # Save the plot as a PNG
#   ggsave(output_file_path, plot = plot_gg, width = 12, height = 8, dpi = 300, bg = "white")
# }

# 
# library(data.table)
# library(UpSetR)
# library(ggplot2)
# library(ggplotify)
# 
# # -----------------------------
# # Settings
# # -----------------------------
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
#                         "Asthma", "Epilepsy", "Cancer", "COPD",
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)
# 
# # -----------------------------
# # 0) Ensure region exists (SAFE update join)
# # -----------------------------
# region_map <- data.table(
#   hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
#                 "Siaya", "Harar", "Haramaya", "Kersa",
#                 "Nanoro", "Dhaka",
#                 "Chakaria", "Matlab"),
#   region = c(rep("Southern Africa", 4),
#              rep("East Africa", 4),
#              rep("West Africa", 1),
#              rep("South Asia", 3))
# )
# 
# upset_data <- copy(master_dataset)
# 
# if (!"region" %in% names(upset_data)) upset_data[, region := NA_character_]
# upset_data[region_map, region := i.region, on = "hdss_name"]
# stopifnot(!any(is.na(upset_data$region)))
# 
# # (optional) region ordering
# region_levels <- c("Southern Africa","East Africa","West Africa","South Asia")
# upset_data[, region := factor(region, levels = region_levels)]
# 
# # -----------------------------
# # 1) Make sure conditions are 0/1 integers
# # -----------------------------
# # (keeps NA as NA; upset() treats non-1 as absence)
# upset_data[, (chronic_conditions) := lapply(.SD, function(x) as.integer(x == 1)),
#            .SDcols = chronic_conditions]
# 
# # -----------------------------
# # Helper to build + save an UpSet plot (returns nothing)
# # -----------------------------
# save_upset <- function(dt_sub, title_text, out_path) {
#   
#   # guard: if no rows, skip
#   if (nrow(dt_sub) == 0) return(invisible(NULL))
#   
#   # UpSetR returns a "upset" object (grid-based)
#   u <- upset(
#     dt_sub[, ..chronic_conditions],
#     sets = chronic_conditions,
#     main.bar.color = "steelblue",
#     sets.bar.color = "darkgreen",
#     keep.order = TRUE,
#     order.by = "freq",
#     mainbar.y.label = "Disease Combination Intersections",
#     sets.x.label = "Disease Frequency",
#     text.scale = c(2, 1.5, 1, 1, 1, 2)
#   )
#   
#   # Convert to ggplot for title + saving
#   p <- ggplotify::as.ggplot(u) +
#     ggtitle(title_text) +
#     theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))
#   
#   ggsave(out_path, plot = p, width = 12, height = 8, dpi = 300, bg = "white")
# }
# 
# # -----------------------------
# # 2) HDSS-level UpSet plots
# # -----------------------------
# hdss_sites <- sort(unique(upset_data$hdss_name))
# 
# for (hdss in hdss_sites) {
#   dt_hdss <- upset_data[hdss_name == hdss]
#   out_file <- file.path(output_directory, paste0("UpSet_Plot_", hdss, ".png"))
#   save_upset(dt_hdss, title_text = hdss, out_path = out_file)
# }
# 
# # -----------------------------
# # 3) REGIONAL OVERALL UpSet plots (one per region)
# # -----------------------------
# regions <- levels(upset_data$region)
# regions <- regions[!is.na(regions)]
# 
# for (rg in regions) {
#   dt_rg <- upset_data[region == rg]
#   out_file <- file.path(output_directory, paste0("UpSet_Plot_Region_", gsub("\\s+", "_", rg), ".png"))
#   save_upset(dt_rg, title_text = paste0(rg, " Overall"), out_path = out_file)
# }
# 
# # -----------------------------
# # 4) (Optional) GLOBAL overall UpSet plot across all sites
# # -----------------------------
# out_file_overall <- file.path(output_directory, "UpSet_Plot_Overall.png")
# save_upset(upset_data, title_text = "Overall", out_path = out_file_overall)



#########################################
#Try Combined upset

library(data.table)
library(ggplot2)
library(patchwork)

# -----------------------------
# Settings
# -----------------------------
chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM",
                        "Asthma", "Epilepsy", "Cancer", "COPD",
                        "Dimentia", "KD", "LD", "Stroke")

output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Ensure region exists (SAFE update join)
# -----------------------------
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro", "Dhaka",
                "Chakaria", "Matlab"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             rep("West Africa", 1),
             rep("South Asia", 3))
)

dt <- copy(master_dataset)
if (!"region" %in% names(dt)) dt[, region := NA_character_]
dt[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(dt$region)))

# Make sure conditions are strict 0/1 (integers)
dt[, (chronic_conditions) := lapply(.SD, function(x) as.integer(x == 1)),
   .SDcols = chronic_conditions]

# -----------------------------
# Helper: matrix-only + counts underneath (aligned)
# -----------------------------
make_upset_matrix_counts <- function(dsub, title_text, top_n = 40, show_legend = FALSE) {
  
  if (nrow(dsub) == 0) return(NULL)
  
  # Build combination key like "010100..."
  mat <- as.matrix(dsub[, ..chronic_conditions])
  comb_key <- apply(mat, 1, paste0, collapse = "")
  comb_dt <- data.table(comb_key = comb_key)
  
  # Count intersections
  comb_counts <- comb_dt[, .N, by = comb_key][order(-N)]
  comb_counts <- comb_counts[1:min(.N, top_n)]
  comb_counts[, col_id := .I]
  
  # Convert comb_key back to 0/1 columns (safe split)
  split_list <- strsplit(comb_counts$comb_key, split = "")
  keep <- vapply(split_list, length, integer(1)) == length(chronic_conditions)
  comb_counts <- comb_counts[keep]
  split_list <- split_list[keep]
  if (nrow(comb_counts) == 0) return(NULL)
  
  comb_mat <- t(vapply(split_list, function(s) as.integer(s), integer(length(chronic_conditions))))
  colnames(comb_mat) <- chronic_conditions
  
  comb_long <- as.data.table(comb_mat)
  comb_long[, col_id := comb_counts$col_id]
  
  # Long format for plotting
  plot_long <- melt(
    comb_long,
    id.vars = "col_id",
    measure.vars = chronic_conditions,
    variable.name = "condition",
    value.name = "present"
  )
  
  # Put Stroke at top, TB at bottom
  plot_long[, condition := factor(condition, levels = rev(chronic_conditions))]
  
  # Degree per column
  deg_dt <- plot_long[present == 1, .(degree = .N), by = col_id]
  plot_long <- merge(plot_long, deg_dt, by = "col_id", all.x = TRUE)
  plot_long[is.na(degree), degree := 0L]
  
  # Degree class for color
  plot_long[, degree_class := fifelse(
    degree == 1, "1 condition",
    fifelse(degree == 2, "2 conditions",
            fifelse(degree >= 3, "3+ conditions", "Other"))
  )]
  plot_long[, degree_class := factor(degree_class,
                                     levels = c("1 condition", "2 conditions", "3+ conditions", "Other"))]
  
  # Segment per column between min and max active condition
  seg_dt <- plot_long[present == 1,
                      .(ymin = min(as.numeric(condition)),
                        ymax = max(as.numeric(condition)),
                        degree_class = degree_class[1]),
                      by = col_id]
  
  # Counts to place UNDER the matrix
  counts_dt <- data.table(
    col_id = comb_counts$col_id,
    n = comb_counts$N
  )
  
  y_count <- 0
  
  # Colors (1 condition dark green)
  deg_cols <- c(
    "1 condition"   = "#006400",
    "2 conditions"  = "#08306B",
    "3+ conditions" = "#8B0000",
    "Other"         = "grey70"
  )
  
  p <- ggplot() +
    
    geom_point(
      data = plot_long,
      aes(x = col_id, y = condition),
      colour = "grey85",
      size = 2.1
    ) +
    
    geom_segment(
      data = seg_dt,
      aes(x = col_id, xend = col_id, y = ymin, yend = ymax, colour = degree_class),
      linewidth = 0.6,
      alpha = 0.9
    ) +
    
    geom_point(
      data = plot_long[present == 1],
      aes(x = col_id, y = condition, colour = degree_class),
      size = 2.3
    ) +
    
    geom_text(
      data = counts_dt,
      aes(x = col_id, y = y_count, label = n),
      angle = 45,
      hjust = 0.5,
      vjust = 1.0,
      size = 3.0,
      colour = "black"
    ) +
    
    scale_colour_manual(values = deg_cols, name = "Intersection degree",
                        breaks = c("1 condition","2 conditions","3+ conditions")) +
    
    scale_x_continuous(breaks = NULL, expand = expansion(mult = c(0.01, 0.01))) +
    
    coord_cartesian(
      ylim = c(-0.8, length(chronic_conditions) + 0.5),
      clip = "off"
    ) +
    
    labs(title = title_text, x = "Intersection size", y = NULL) +
    
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14, margin = margin(b = 8)),
      axis.text.y = element_text(size = 9),
      axis.text.x = element_blank(),
      axis.ticks.x = element_blank(),
      panel.grid = element_blank(),
      legend.title = element_text(face = "bold"),
      plot.margin = margin(10, 10, 22, 10)
    )
  
  if (!show_legend) p <- p + theme(legend.position = "none")
  
  p
}

# -----------------------------
# Function: build ONE REGION page (overall + sites) + save
# -----------------------------
make_region_page <- function(region_name, site_vec, dt, top_n = 40) {
  
  # build plots (overall has legend ON)
  p_overall <- make_upset_matrix_counts(dt[region == region_name],
                                        paste0(region_name, " Overall"),
                                        top_n = top_n, show_legend = TRUE)
  
  site_plots <- lapply(site_vec, function(s) {
    make_upset_matrix_counts(dt[region == region_name & hdss_name == s], s, top_n = top_n)
  })
  names(site_plots) <- site_vec
  
  # drop NULLs safely
  site_plots <- Filter(Negate(is.null), site_plots)
  
  # if overall missing, stop early
  if (is.null(p_overall)) return(NULL)
  
  # layout: overall spans top row; rest auto grid
  # if 4 sites (SA/EA) -> 2x2 under overall, else (2 sites) -> 1 row under overall
  if (length(site_plots) >= 4) {
    composed <- (p_overall | p_overall) /
      (site_plots[[1]] | site_plots[[2]]) /
      (site_plots[[3]] | site_plots[[4]])
  } else if (length(site_plots) == 3) {
    composed <- (p_overall | p_overall) /
      (site_plots[[1]] | site_plots[[2]]) /
      (site_plots[[3]] | site_plots[[3]])
  } else if (length(site_plots) == 2) {
    composed <- (p_overall | p_overall) /
      (site_plots[[1]] | site_plots[[2]])
  } else if (length(site_plots) == 1) {
    composed <- (p_overall | p_overall) /
      (site_plots[[1]] | site_plots[[1]])
  } else {
    composed <- (p_overall | p_overall)
  }
  
  # one legend collected
  composed <- composed +
    plot_layout(guides = "collect") &
    theme(legend.position = "right")
  
  composed <- composed +
    plot_annotation(
      title = paste0("Multimorbidity Combinations — ", region_name),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  # Save
  safe_region <- gsub("\\s+", "", region_name)
  
  out_png <- file.path(output_directory,
                       paste0("UpSet_MatrixOnly_Counts_", safe_region, "_OnePage_ONELEGEND.png"))
  ggsave(out_png, composed, width = 18, height = 12, dpi = 300, bg = "white")
  
  out_pdf <- file.path(output_directory,
                       paste0("UpSet_MatrixOnly_Counts_", safe_region, "_OnePage_ONELEGEND.pdf"))
  ggsave(out_pdf, composed, width = 18, height = 12, bg = "white")
  
  composed
}

# -----------------------------
# Regions + sites
# -----------------------------
regions_sites <- list(
  "Southern Africa" = c("Agincourt", "AHRI", "DIMAMO", "Karonga"),
  "East Africa"     = c("Siaya", "Harar", "Haramaya", "Kersa"),
  "West Africa"     = c("Nanoro"),
  "South Asia"      = c("Dhaka","Chakaria", "Matlab")
)

# -----------------------------
# Build + save ALL REGION pages
# -----------------------------
region_pages <- lapply(names(regions_sites), function(rg) {
  make_region_page(rg, regions_sites[[rg]], dt, top_n = 40)
})
names(region_pages) <- names(regions_sites)

# Optional: print one (or loop print all)
print(region_pages[["Southern Africa"]])
lapply(region_pages, print)




# #####################################################
# #Combination
# #####################################################
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Filter data for Agincourt HDSS
# agincourt_data <- master_dataset[hdss_name == "Agincourt"]
# 
# # Replace NA values with 0 for chronic conditions
# agincourt_data[, (chronic_conditions) := lapply(.SD, function(x) ifelse(is.na(x), 0, x)), .SDcols = chronic_conditions]
# 
# # Create a disease combination pattern for Agincourt
# agincourt_data[, Disease_Combination_Pattern := apply(.SD, 1, function(x) paste(as.numeric(x == 1), collapse = "")), .SDcols = chronic_conditions]
# agincourt_data[, Disease_Combination := apply(.SD, 1, function(x) paste(names(x)[x == 1], collapse = ", ")), .SDcols = chronic_conditions]
# agincourt_data[ Disease_Combination == "", Disease_Combination := "None"]
# 
# # Count occurrences of each combination in Agincourt
# agincourt_combinations <- agincourt_data[, .(Count = .N), by = .(Disease_Combination, Disease_Combination_Pattern)]
# agincourt_combinations[, Proportion := round((Count / nrow(agincourt_data)) * 100, 2)]
# 
# # Select the top 30 combinations by proportion
# top_30_agincourt <- agincourt_combinations[order(-Proportion)][1:100, .(Disease_Combination, Disease_Combination_Pattern)]
# 
# # Initialize an empty list to store results for each HDSS
# long_format_list <- list()
# 
# # Calculate count and proportion for each top 30 combination in each HDSS and store in long format
# for (hdss in unique(master_dataset$hdss_name)) {
#   hdss_data <- master_dataset[hdss_name == hdss]
#   hdss_total_population <- nrow(hdss_data)
#   
#   # Create disease combination pattern for this HDSS
#   hdss_data[, (chronic_conditions) := lapply(.SD, function(x) ifelse(is.na(x), 0, x)), .SDcols = chronic_conditions]
#   hdss_data[, Disease_Combination_Pattern := apply(.SD, 1, function(x) paste(as.numeric(x == 1), collapse = "")), .SDcols = chronic_conditions]
#   
#   # Count the occurrences of each top combination in this HDSS
#   hdss_counts <- hdss_data[Disease_Combination_Pattern %in% top_30_agincourt$Disease_Combination_Pattern, 
#                            .(Count = .N), by = Disease_Combination_Pattern]
#   
#   # Merge with top 30 Agincourt combinations and calculate proportions
#   hdss_summary <- merge(top_30_agincourt, hdss_counts, by = "Disease_Combination_Pattern", all.x = TRUE)
#   hdss_summary[, Count := ifelse(is.na(Count), 0, Count)]
#   hdss_summary[, Proportion := round((Count / hdss_total_population) * 100, 2)]
#   
#   # Combine Count and Proportion into a single column in the format "N(%)"
#   hdss_summary[, Count_Proportion := paste0(Count, " (", Proportion, "%)")]
#   
#   # Rename the combined column to include the HDSS name and store in long format
#   hdss_summary <- hdss_summary[, .(Disease_Combination_Pattern, Disease_Combination, Count_Proportion)]
#   setnames(hdss_summary, "Count_Proportion", paste0(hdss))  # Explicitly set the HDSS name as the column name
#   long_format_list[[hdss]] <- hdss_summary
# }
# 
# # Combine all HDSS data in wide format
# final_wide_data <- Reduce(function(x, y) merge(x, y, by = c("Disease_Combination_Pattern", "Disease_Combination"), all = TRUE), long_format_list)
# 
# # Order by Agincourt's top 30 combinations
# final_wide_data <- final_wide_data[order(match(Disease_Combination_Pattern, top_30_agincourt$Disease_Combination_Pattern))]
# 
# 
# datatable(final_wide_data, options = list(pageLength = 10, autoWidth = TRUE,
#                                           columnDefs = list(list(className = 'dt-center', targets = "_all"))),
#           rownames = FALSE)
# 
# 
# 
# 
# #__________________________
# #Seperate tables
# #__________________________
# 
# # List of chronic condition variables
# chronic_conditions <- c("TB", "HIV", "HPT", "HD", "DM", 
#                         "Asthma", "Epilepsy", "Cancer", "COPD", 
#                         "Dimentia", "KD", "LD", "Stroke")
# 
# # Create the 'combination_tables' folder in 'Results'
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/combination_tables"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Loop through each HDSS
# for (hdss in unique(master_dataset$hdss_name)) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset[hdss_name == hdss]
#   hdss_total_population <- nrow(hdss_data)
#   
#   # Replace NA values with 0 for chronic conditions
#   hdss_data[, (chronic_conditions) := lapply(.SD, function(x) ifelse(is.na(x), 0, x)), .SDcols = chronic_conditions]
#   
#   # Create disease combination patterns and names
#   hdss_data[, Disease_Combination_Pattern := apply(.SD, 1, function(x) paste(as.numeric(x == 1), collapse = "")), .SDcols = chronic_conditions]
#   hdss_data[, Disease_Combination := apply(.SD, 1, function(x) paste(names(x)[x == 1], collapse = ", ")), .SDcols = chronic_conditions]
#   hdss_data[ Disease_Combination == "", Disease_Combination := "None"]
#   
#   # Count occurrences of each combination
#   hdss_combinations <- hdss_data[, .(Count = .N), by = .(Disease_Combination, Disease_Combination_Pattern)]
#   hdss_combinations[, Proportion := round((Count / hdss_total_population) * 100, 2)]
#   
#   # Order by count and select the top 30 combinations
#   top_30_combinations <- hdss_combinations[order(-Count)][1:30]
#   
#   # Create an interactive datatable
#   datatable_output <- datatable(top_30_combinations, 
#                                 options = list(pageLength = 10, autoWidth = TRUE,
#                                                columnDefs = list(list(className = 'dt-center', targets = "_all"))),
#                                 rownames = FALSE)
#   
#   # Save the datatable as an HTML file
#   output_file_path <- file.path(output_directory, paste0("Combination_Table_", hdss, ".html"))
#   saveWidget(datatable_output, file = output_file_path, selfcontained = TRUE)
# }


#_____________________________________________
#LCA
#_____________________________________________

# ============================================================
# LCA (majority rule) + Multinomial regression + New plots
# OVERALL POOLED (all HDSS combined)
# ============================================================

library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")

req_cols <- c(disease_cols, covariates)

# -----------------------------
# Helpers
# -----------------------------

# Clean / standardize covariates into factors with sensible reference levels
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex: 0 female, 1 male  (force as factor with Female baseline)
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol (try to interpret 0/1 or Yes/No)
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco (try to interpret 0/1 or Yes/No)
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status (keep your values; set first level as baseline if "Married" exists)
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period / region / age_group as factors (keep existing ordering if already factor)
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]  # baseline = first level (you can reorder if needed)
  
  dt
}

# label cleaner (for forest plot)
clean_term_label <- function(term) {
  
  term <- gsub("`", "", term)
  
  # ---- Sex ----
  if (term == "sexMale")
    return("Sex: Male vs Female")
  
  # ---- Age group ----
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  # ---- Alcohol ----
  if (term == "AlcoholYes")
    return("Alcohol: Yes vs No")
  
  # ---- Tobacco ----
  if (term == "TobaccoYes")
    return("Tobacco: Yes vs No")
  
  # ---- Marital status ----
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  # ---- Region ----
  if (startsWith(term, "region")) {
    lvl <- sub("^region", "", term)
    return(paste0("Region: ", lvl, " vs Southern Africa"))
  }
  
  # ---- Period ----
  if (startsWith(term, "period")) {
    lvl <- sub("^period", "", term)
    return(paste0("Period: ", lvl, " vs Pre-COVID"))
  }
  
  term
}


cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

# -----------------------------
# 1) LCA majority-rule runner
# -----------------------------
# -----------------------------
# 1) LCA majority-rule runner  (UPDATED: threshold + min diseases per class)
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  
  # Keep only disease columns for LCA
  lca_dt <- dt[, ..disease_cols]
  
  # Clean & factorize to 0/1 factors (poLCA expects categorical)
  lca_dt <- as.data.frame(lca_dt)
  lca_dt <- lca_dt %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 1000, na.rm = FALSE, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  # majority vote
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  # Save model selection table
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf(
    "Selected k=%d (wins=%d). AIC=%d BIC=%d G2=%d X2=%d",
    best_k,
    wins[k == best_k, wins],
    best_aic_k, best_bic_k, best_g2_k, best_x2_k
  ))
  
  # ------------------------------------------------------------
  # Extract probability of "1" for each disease in each class
  # ------------------------------------------------------------
  probs <- best_model$probs
  
  # Build a long table: Disease, Class, Probability(P=1)
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    
    # probability for category "1" if present, otherwise first column
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  
  setorder(class_probs, Class, -Probability)
  
  # Helper: choose diseases for ONE class (no .SD usage -> avoids promise recursion)
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    
    # 1) take those above threshold
    picked <- df_one[Probability >= sig_thr, Disease]
    
    # 2) enforce minimum count
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    
    # return as comma-separated label
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class,
         file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  # Class proportions
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = assignments,
    props = props,
    diseases_by_class = diseases_by_class,
    class_probs = class_probs
  )
}


# -----------------------------
# 2) Membership plot (replace pie)
#    Single panel for pooled dataset
# -----------------------------
plot_membership_bars <- function(props, output_prefix) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  # ------------------------------------------------------------
  # Build TOP STRIP text:
  # - NO "Pooled (all HDSS)" repetition
  # - max 3 classes per row
  # ------------------------------------------------------------
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  # group into rows of 3 classes
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  
  plot_df$facet <- strip_text  # same facet value for all rows
  
  p <- ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(
      aes(label = sprintf("%.2f%%", ClassPercent)),
      vjust = -0.35,
      size = 4.2,
      fontface = "bold"
    ) +
    
    facet_wrap(~ facet, nrow = 1) +
    
    labs(
      title = "Latent Class Membership — Pooled (all HDSS)",
      x = NULL,
      y = "Class membership (%)"
    ) +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    
    theme_bw(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(
        size = 11, face = "bold",
        hjust = 0, lineheight = 1.15
      ),
      strip.placement = "outside",
      
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 11, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      
      plot.margin = margin(t = 18, r = 16, b = 12, l = 16)
    )
  
  ggsave(file.path(output_directory, paste0(output_prefix, "_MembershipBars.png")),
         p, width = 14, height = 6, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(output_prefix, "_MembershipBars.pdf")),
         p, width = 14, height = 6, bg = "white")
  
  p
}



# -----------------------------
# 3) Multinomial regression + forest plot
# -----------------------------
run_multinom_lca <- function(dt, class_assignments, props, output_prefix, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  # attach class
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  # baseline = largest class
  largest_class <- props[which.max(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(largest_class))]
  
  # model
  form <- as.formula("LCA_Class ~ age_group + sex + marriage_status + Alcohol + Tobacco + region + period")
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Class"
  td <- td[td$term != "(Intercept)", ]
  
  # term labels
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  
  # significance
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  
  # cap ORs for plotting
  td <- cap_extreme_ors(td, max_or = max_or)
  
  # formatted table string
  td$or_ci_formatted <- sprintf(
    "%.2f (%.2f–%.2f)%s",
    td$estimate_original,
    td$conf.low_original,
    td$conf.high_original,
    ifelse(td$capped, "*", "")
  )
  
  # Add class label: "Class k:\nDiseases"
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  # save OR table
  fwrite(as.data.table(td),
         file.path(output_directory, paste0(output_prefix, "_Multinom_ORs.csv")))
  
  # forest plot
  make_forest <- function(td, title_text, max_or = 50) {
    
    # order terms by group blocks
    term_levels <- unique(td$term_label)
    term_levels <- term_levels[!is.na(term_levels)]
    
    # keep a stable order: age, sex, marital, alcohol, tobacco, region, period
    block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:", "Region:", "Period:")
    ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
    ordered <- c(ordered, setdiff(term_levels, ordered))
    td$term_label <- factor(td$term_label, levels = rev(ordered))
    
    p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
      geom_point(size = 3.4, stroke = 1) +
      geom_errorbarh(height = 0.22, linewidth = 1.2) +
      scale_x_log10(
        breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
        limits = c(0.05, max_or * 1.05),
        expand = expansion(mult = c(0.05, 0.05))
      ) +
      scale_shape_manual(values = c("Significant" = 16, "NS" = 1), guide = guide_legend(title = NULL)) +
      labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
      facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
      theme_bw(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        strip.text = element_text(size = 11, face = "bold"),
        axis.text.y = element_text(size = 10, face = "bold"),
        axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
        panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom",
        strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.1),
        panel.border = element_rect(color = "gray20", linewidth = 1.3),
        plot.margin = margin(5, 15, 5, 10)
      )
    
    if (any(td$capped, na.rm = TRUE)) {
      capped_df <- td[td$capped %in% TRUE, ]
      p <- p + geom_text(
        data = capped_df,
        aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
        inherit.aes = FALSE,
        size = 5,
        color = "gray20",
        hjust = 1,
        vjust = 0.5,
        fontface = "bold"
      )
    }
    
    p
  }
  
  forest <- make_forest(td, "Multinomial Odds Ratios by LCA Class — Pooled (all HDSS)", max_or = max_or)
  
  ggsave(file.path(output_directory, paste0(output_prefix, "_Forest_ORs.png")),
         forest, width = 18, height = 12, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(output_prefix, "_Forest_ORs.pdf")),
         forest, width = 18, height = 12, bg = "white")
  
  list(model = mod, td = td, forest = forest)
}

# ============================================================
# RUN: pooled all-HDSS
# ============================================================

# Ensure required columns exist
missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))

dt_all <- as.data.table(master_dataset[, ..req_cols])

# Run LCA (majority) on pooled dataset
lca_out <- run_lca_majority(
  dt_all,
  output_prefix = "Pooled_AllHDSS",
  sig_thr = 0.40,   # threshold for defining "core" diseases
  min_k  = 2       # enforce ≥2 diseases per class
)


# Membership bar plot (replaces pie)
p_membership <- plot_membership_bars(lca_out$props, output_prefix = "Pooled_AllHDSS")

# Multinomial regression + forest plot
mn_out <- run_multinom_lca(
  dt = dt_all,
  class_assignments = lca_out$assignments,
  props = lca_out$props,
  output_prefix = "Pooled_AllHDSS",
  max_or = 50
)

# Print plots in session
print(p_membership)
print(mn_out$forest)

message("DONE ✅ Outputs saved in: ", output_directory)


# names(master_dataset)
# 
# # Load Required Libraries
# library(dplyr)
# library(poLCA)
# library(data.table)
# library(ggplot2)
# library(tidyr)
# library(stringr)   # for str_wrap()
# 
# # Define Output Directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define Periods
# period_labels <- list(
#   "Pre-COVID" = c(2018, 2019),
#   "COVID"     = c(2020, 2021)
# )
# 
# # Define the disease columns
# req_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
#               "Cancer","COPD","Dimentia","KD","LD","Stroke")
# 
# # Helper Function: Run LCA + Pie‐Chart on Full Dataset with majority‐rule selection
# run_lca_full <- function(data, output_prefix) {
#   # 1. Clean & factorize
#   data <- data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0,1)), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # 2. Skip if too small
#   if (nrow(data) < 50) {
#     cat("Skipping", output_prefix, "- insufficient data.\n")
#     return(NULL)
#   }
#   
#   # 3. Define LCA formula
#   formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                    Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # 4. Fit models for k = 2…6, collect stats
#   results <- lapply(2:6, function(k) {
#     m <- tryCatch(poLCA(formula, data = data, nclass = k, maxiter = 1000, na.rm = FALSE),
#                   error = function(e) NULL)
#     if (is.null(m)) return(NULL)
#     data.table(k        = k,
#                model    = list(m),
#                AIC      = m$aic,
#                BIC      = m$bic,
#                G2       = m$Gsq,
#                X2       = m$Chisq)
#   })
#   results <- rbindlist(results, fill = TRUE)
#   if (nrow(results) == 0) return(NULL)
#   
#   # 5. Majority rule: for each criterion, pick the k with minimum
#   best_aic_k <- results[which.min(AIC), k]
#   best_bic_k <- results[which.min(BIC), k]
#   best_g2_k  <- results[which.min(G2), k]
#   best_x2_k  <- results[which.min(X2), k]
#   
#   # Count wins per k
#   wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
#   best_k <- wins[which.max(wins), k]
#   
#   # Extract best model object
#   best_model <- results[k == best_k, model][[1]]
#   
#   cat(sprintf("Selected k = %d by majority vote (AIC: %d, BIC: %d, G2: %d, X2: %d)\n",
#               best_k, best_aic_k, best_bic_k, best_g2_k, best_x2_k))
#   
#   # 6. Extract signature diseases (Pr ≥ 0.8)
#   probs       <- best_model$probs
#   class_probs <- rbindlist(lapply(names(probs), function(var) {
#     data.table(
#       Disease     = var,
#       Class       = gsub("class\\s*|:", "", rownames(probs[[var]])) %>% as.numeric(),
#       Probability = as.vector(probs[[var]][,1])
#     )
#   }))
#   sig         <- class_probs[Probability >= 0.95]
#   diseases_by_class <- sig[, .(Diseases = paste(Disease, collapse = ", ")), by = Class]
#   
#   # 7. Save disease‐class CSV
#   fwrite(diseases_by_class,
#          file = file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
#   cat("✔ Saved", output_prefix, "disease classes CSV.\n")
#   
#   # 8. Compute class proportions
#   assignments <- best_model$predclass
#   props_dt     <- as.data.table(table(Class = assignments))
#   setnames(props_dt, "N", "Count")
#   props_dt[, Class := as.numeric(Class)]
#   props_dt[, Proportion := Count / sum(Count)]
#   
#   # 9. Merge diseases, wrap labels
#   props_dt <- merge(props_dt, diseases_by_class, by = "Class", all.x = TRUE)
#   props_dt[, Label := paste0("Class ", Class, ":\n(", Diseases, ")")]
#   props_dt[, Label := str_wrap(Label, width = 25)]
#   
#   # 10. Create pie‐chart (title centered)
#   pie <- ggplot(props_dt, aes(x = "", y = Proportion, fill = Label)) +
#     geom_col(color = "white") +
#     coord_polar(theta = "y") +
#     labs(title = paste0("LCA Clusters: ", output_prefix), fill = NULL) +
#     theme_void() +
#     theme(
#       plot.title  = element_text(hjust = 0.5, vjust = 0.5),
#       legend.text = element_text(size = 8)
#     )
#   
#   # 11. Display in R
#   print(pie)
#   
#   # 12. Save pie‐chart
#   ggsave(
#     filename = file.path(output_directory, paste0(output_prefix, "_PieChart.png")),
#     plot    = pie,
#     width   = 6, height = 6, dpi = 300, bg = "white"
#   )
#   cat("✔ Saved", output_prefix, "pie chart.\n\n")
#   
#   invisible(diseases_by_class)
# }
# 
# # 1. Run on Full dataset (no time division)
# full_all <- master_dataset
# if (!all(req_cols %in% names(full_all))) {
#   stop("Missing disease columns in master_dataset for 'Full'")
# }
# run_lca_full(full_all %>% dplyr::select(all_of(req_cols)), "Full Dataset")
# 
# # 2. Then run by Pre-COVID & COVID
# for (period_name in names(period_labels)) {
#   tmp <- master_dataset %>%
#     filter(yod %in% period_labels[[period_name]])
#   
#   if (!all(req_cols %in% names(tmp))) {
#     stop("Missing disease columns in master_dataset for period: ", period_name)
#   }
#   
#   run_lca_full(tmp %>% dplyr::select(all_of(req_cols)),
#                paste0("Full Dataset _", period_name))
# }
# 


##############################################
# Regional
###############################################

#_____________________________________________
# LCA (majority rule) + Multinomial regression + New plots
# RUN PER REGION (drop region from multinomial within-region)
# Produces outputs for: Southern Africa, East Africa, West Africa, South Asia
#_____________________________________________


unique(master_dataset$hdss_name)
master_dataset[hdss_name %in% c("Dakar", "Dakar HDSS"), hdss_name := "Dhaka"]

unique(master_dataset$hdss_name)

desired_hdss_order <- c("Agincourt", "AHRI", "DIMAMO","Manhica", "Karonga", "Siaya",
                        "Harar", "Haramaya","Kersa","Nanoro", "Chakaria",
                        "Manyatta", "Matlab", "Dhaka")

# ---- Map HDSS -> Region ----
region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro",
                "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)

library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)

set.seed(20240215)  # choose any fixed integer


# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")
req_cols <- c(disease_cols, covariates)

# -----------------------------
# Helpers
# -----------------------------

prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]  # ensure your reference is truly the first level
  
  dt
}

clean_term_label <- function(term) {
  
  term <- gsub("`", "", term)
  
  # ---- Sex ----
  if (term == "sexMale")
    return("Sex: Male vs Female")
  
  # ---- Age group ----
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  # ---- Alcohol ----
  if (term == "AlcoholYes")
    return("Alcohol: Yes vs No")
  
  # ---- Tobacco ----
  if (term == "TobaccoYes")
    return("Tobacco: Yes vs No")
  
  # ---- Marital status ----
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  # ---- Period ----
  if (startsWith(term, "period")) {
    lvl <- sub("^period", "", term)
    return(paste0("Period: ", lvl, " vs Pre-COVID"))
  }
  
  # (region removed from within-region models)
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

# -----------------------------
# 1) LCA majority-rule runner
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 1) {
  
  lca_dt <- dt[, ..disease_cols]
  
  lca_dt <- as.data.frame(lca_dt)
  lca_dt <- lca_dt %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 1000, na.rm = FALSE, #nrep     = 20
             verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf(
    "[%s] Selected k=%d (wins=%d). AIC=%d BIC=%d G2=%d X2=%d",
    output_prefix,
    best_k,
    wins[k == best_k, wins],
    best_aic_k, best_bic_k, best_g2_k, best_x2_k
  ))
  
  probs <- best_model$probs
  
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  
  setorder(class_probs, Class, -Probability)
  
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class,
         file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = assignments,
    props = props,
    diseases_by_class = diseases_by_class,
    class_probs = class_probs
  )
}

# -----------------------------
# 2) Membership plot (replaces pie)
# -----------------------------
plot_membership_bars <- function(props, output_prefix, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  
  plot_df$facet <- strip_text
  
  p <- ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(
      aes(label = sprintf("%.2f%%", ClassPercent)),
      vjust = -0.35,
      size = 4.2,
      fontface = "bold"
    ) +
    facet_wrap(~ facet, nrow = 1) +
    labs(
      title = title_text,
      x = NULL,
      y = "Class membership (%)"
    ) +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 11, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 11, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 18, r = 16, b = 12, l = 16)
    )
  
  ggsave(file.path(output_directory, paste0(output_prefix, "_MembershipBars.png")),
         p, width = 14, height = 6, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(output_prefix, "_MembershipBars.pdf")),
         p, width = 14, height = 6, bg = "white")
  
  p
}

# -----------------------------
# 3) Multinomial regression + forest plot (NO region term)
# -----------------------------
run_multinom_lca <- function(dt, class_assignments, props, output_prefix, title_prefix, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  # largest_class <- props[which.max(ClassPercent), Class]
  # dat[, LCA_Class := factor(LCA_Class)]
  # dat[, LCA_Class := relevel(LCA_Class, ref = as.character(largest_class))]
  # baseline = smallest class (within this region/HDSS subset)
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  
  # NOTE: region DROPPED
  form <- as.formula("LCA_Class ~ age_group + sex + marriage_status + Alcohol + Tobacco + period")
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Class"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  
  td <- cap_extreme_ors(td, max_or = max_or)
  
  td$or_ci_formatted <- sprintf(
    "%.2f (%.2f–%.2f)%s",
    td$estimate_original,
    td$conf.low_original,
    td$conf.high_original,
    ifelse(td$capped, "*", "")
  )
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  fwrite(as.data.table(td),
         file.path(output_directory, paste0(output_prefix, "_Multinom_ORs.csv")))
  
  make_forest <- function(td, title_text, max_or = 50) {
    
    term_levels <- unique(td$term_label)
    term_levels <- term_levels[!is.na(term_levels)]
    
    # stable block order WITHOUT region
    block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:", "Period:")
    ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
    ordered <- c(ordered, setdiff(term_levels, ordered))
    td$term_label <- factor(td$term_label, levels = rev(ordered))
    
    p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
      geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
      geom_point(size = 3.4, stroke = 1) +
      geom_errorbarh(height = 0.22, linewidth = 1.2) +
      scale_x_log10(
        breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
        limits = c(0.05, max_or * 1.05),
        expand = expansion(mult = c(0.05, 0.05))
      ) +
      scale_shape_manual(values = c("Significant" = 16, "NS" = 1), guide = guide_legend(title = NULL)) +
      labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
      facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
      theme_bw(base_size = 14) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        strip.text = element_text(size = 11, face = "bold"),
        axis.text.y = element_text(size = 10, face = "bold"),
        axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
        panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_blank(),
        legend.position = "bottom",
        strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.1),
        panel.border = element_rect(color = "gray20", linewidth = 1.3),
        plot.margin = margin(5, 15, 5, 10)
      )
    
    if (any(td$capped, na.rm = TRUE)) {
      capped_df <- td[td$capped %in% TRUE, ]
      p <- p +
        geom_text(
          data = capped_df,
          aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
          inherit.aes = FALSE,
          size = 5,
          color = "gray20",
          hjust = 1,
          vjust = 0.5,
          fontface = "bold"
        )
    }
    
    p
  }
  
  forest <- make_forest(td, paste0("Multinomial Odds Ratios by LCA Class — ", title_prefix), max_or = max_or)
  
  ggsave(file.path(output_directory, paste0(output_prefix, "_Forest_ORs.png")),
         forest, width = 18, height = 12, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(output_prefix, "_Forest_ORs.pdf")),
         forest, width = 18, height = 12, bg = "white")
  
  list(model = mod, td = td, forest = forest)
}

# ============================================================
# RUN: PER REGION
# ============================================================

# Ensure required columns exist
missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, 
                                                                                collapse = ", "))

dt_all <- as.data.table(master_dataset[, ..req_cols])

regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

for (r in regions_to_run) {
  
  dt_r <- dt_all[region == r]
  
  if (nrow(dt_r) < 50) {
    message("Skipping region: ", r, " (n < 50).")
    next
  }
  
  safe_prefix <- gsub("\\s+", "", r)  # e.g., "SouthernAfrica"
  output_prefix <- paste0("Region_", safe_prefix)
  
  # ---- LCA ----
  lca_out <- run_lca_majority(
    dt_r,
    output_prefix = output_prefix,
    sig_thr = 0.40,
    min_k  = 1
  )
  
  # ---- Membership plot ----
  p_membership <- plot_membership_bars(
    lca_out$props,
    output_prefix = output_prefix,
    title_text = paste0("Latent Class Membership — ", r)
  )
  
  # ---- Multinomial (region removed) ----
  mn_out <- run_multinom_lca(
    dt = dt_r,
    class_assignments = lca_out$assignments,
    props = lca_out$props,
    output_prefix = output_prefix,
    title_prefix = r,
    max_or = 50
  )
  
  print(p_membership)
  print(mn_out$forest)
  
  message("DONE ✅ Region: ", r, " | Outputs saved with prefix: ", output_prefix)
}

message("ALL DONE ✅ Outputs saved in: ", output_directory)


#####################################
#With period
#######################################

##############################################
# LCA by REGION × PERIOD (Pre_Covid vs Covid)
# - Runs LCA separately within each REGION × PERIOD
# - Same outputs/layout style as your PAM version:
#   * Model selection CSV
#   * Disease_Classes CSV
#   * MembershipBars (per period)
#   * Multinom ORs CSV (per period)
#   * Forest (per period)
#   * Combined Membership plot: Pre-Covid LEFT | Covid RIGHT
#   * Combined Forest plot:     Pre-Covid LEFT | Covid RIGHT (if both exist)
##############################################

library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")
req_cols <- c(disease_cols, covariates)

# -----------------------------
# Helpers
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  # period will not be in model within-period (constant), kept here for safety
  if (startsWith(term, "period")) {
    lvl <- sub("^period", "", term)
    return(paste0("Period: ", lvl, " vs Pre-COVID"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

# keep only covariates that actually vary (>=2 levels)
build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# -----------------------------
# 1) LCA majority-rule runner
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  
  lca_dt <- dt[, ..disease_cols]
  
  lca_dt <- as.data.frame(lca_dt)
  lca_dt <- lca_dt %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 1000, na.rm = FALSE, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).",
                  output_prefix, best_k, wins[k == best_k, wins]))
  
  probs <- best_model$probs
  
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  
  setorder(class_probs, Class, -Probability)
  
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class,
         file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = assignments,
    props = props,
    diseases_by_class = diseases_by_class,
    class_probs = class_probs
  )
}

# -----------------------------
# 2) Membership plot (ONE period subset) - no saving here
# -----------------------------
plot_membership_one_period <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClassPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Class membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

# -----------------------------
# 3) Multinomial regression + forest plot (WITHIN period)
#    - baseline = smallest class
#    - drops covariates with <2 levels
# -----------------------------
run_multinom_lca_within_period <- function(dt, class_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  # baseline = smallest class
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  # candidate terms (NO region; period is constant inside subset)
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("LCA_Class ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Class"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  # order terms
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1), guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# MAIN LOOP: REGION × PERIOD SPLIT (Pre_Covid LEFT | Covid RIGHT)
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))

dt_all <- as.data.table(master_dataset)[, ..req_cols]

regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

all_combined_membership_plots <- list()
all_combined_forest_plots <- list()

for (r in regions_to_run) {
  
  dt_r <- dt_all[region == r]
  if (nrow(dt_r) < 50) {
    message("Skipping region: ", r, " (n < 50).")
    next
  }
  
  safe_region <- gsub("\\s+", "", r)
  base_prefix <- paste0("Region_", safe_region, "_LCA_PeriodSplit")
  
  # -------------------------
  # Pre-Covid (LEFT)
  # -------------------------
  dt_pre <- dt_r[period == "Pre_Covid"]
  lca_pre <- mem_pre <- mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    pre_prefix <- paste0("Region_", safe_region, "_Pre_Covid_LCA")
    
    lca_pre <- run_lca_majority(dt_pre, output_prefix = pre_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_pre <- plot_membership_one_period(lca_pre$props,
                                          title_text = paste0(r, " — Pre-Covid"))
    
    # Save membership plot (same filenames style)
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.png")),
           mem_pre, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.pdf")),
           mem_pre, width = 14, height = 6, bg = "white")
    
    mn_pre <- run_multinom_lca_within_period(dt_pre, lca_pre$assignments, lca_pre$props,
                                             title_text = paste0("Multinomial ORs — ", r, " (Pre-Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0(pre_prefix, "_Multinom_ORs.csv")))
      
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.png")),
             mn_pre$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.pdf")),
             mn_pre$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Pre-Covid for region ", r, " (n < 50).")
  }
  
  # -------------------------
  # Covid (RIGHT)
  # -------------------------
  dt_cov <- dt_r[period == "Covid"]
  lca_cov <- mem_cov <- mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    cov_prefix <- paste0("Region_", safe_region, "_Covid_LCA")
    
    lca_cov <- run_lca_majority(dt_cov, output_prefix = cov_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_cov <- plot_membership_one_period(lca_cov$props,
                                          title_text = paste0(r, " — Covid"))
    
    # Save membership plot
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.png")),
           mem_cov, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.pdf")),
           mem_cov, width = 14, height = 6, bg = "white")
    
    mn_cov <- run_multinom_lca_within_period(dt_cov, lca_cov$assignments, lca_cov$props,
                                             title_text = paste0("Multinomial ORs — ", r, " (Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0(cov_prefix, "_Multinom_ORs.csv")))
      
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.png")),
             mn_cov$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.pdf")),
             mn_cov$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Covid for region ", r, " (n < 50).")
  }
  
  # -------------------------
  # Placeholders if missing
  # -------------------------
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() + theme_void() +
      ggtitle(paste0(r, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() + theme_void() +
      ggtitle(paste0(r, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # -------------------------
  # Combined membership: Pre LEFT | Covid RIGHT
  # -------------------------
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("Latent Class Membership — ", r, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
         mem_combo, width = 20, height = 7, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.pdf")),
         mem_combo, width = 20, height = 7, bg = "white")
  
  all_combined_membership_plots[[r]] <- mem_combo
  
  # -------------------------
  # Combined forest: Pre LEFT | Covid RIGHT (if both)
  # -------------------------
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by LCA Class — ", r, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
           forest_combo, width = 26, height = 10, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.pdf")),
           forest_combo, width = 26, height = 10, bg = "white")
    
    all_combined_forest_plots[[r]] <- forest_combo
    
  } else if (!is.null(mn_pre)) {
    all_combined_forest_plots[[r]] <- mn_pre$forest
  } else if (!is.null(mn_cov)) {
    all_combined_forest_plots[[r]] <- mn_cov$forest
  }
  
  message("Processed region: ", r)
}

# ============================================================
# PRINT ALL COMBINED PLOTS
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING ALL COMBINED PLOTS (LCA)\n")
cat(strrep("=", 80), "\n\n")

cat(paste0("\n", strrep("-", 80), "\n"))
cat("COMBINED MEMBERSHIP PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("-", 80), "\n\n")
for (r in names(all_combined_membership_plots)) {
  cat("\nRegion:", r, "\n")
  print(all_combined_membership_plots[[r]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("COMBINED FOREST PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("=", 80), "\n\n")
for (r in names(all_combined_forest_plots)) {
  cat("\nRegion:", r, "\n")
  print(all_combined_forest_plots[[r]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)
message("All combined plots have been printed to the R console.")


# # Define Output Directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define Periods
# period_labels <- list(
#   "Pre-COVID" = c(2018, 2019),
#   "COVID"     = c(2020, 2021)
# )
# 
# # Define HDSS Regions
# hdss_regions <- list(
#   "West_Africa"     = c("Dakar", "Nanoro"),
#   "East_Africa"     = c("Siaya", "Manyatta", "Harar", "Haramaya", "Kersa"),
#   "Southern_Africa" = c("Agincourt", "DIMAMO", "AHRI", "Karonga"),
#   "South_Asia"      = c("Matlab", "Chakaria")
# )
# 
# # Define the disease columns
# req_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
#               "Cancer","COPD","Dimentia","KD","LD","Stroke")
# 
# # Helper Function: Run LCA + Pie‐Chart on any subset
# run_lca_full <- function(data, output_prefix) {
#   # 1. Clean & factorize
#   data <- data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0,1)), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # 2. Skip if too small
#   if (nrow(data) < 50) {
#     cat("Skipping", output_prefix, "- insufficient data.\n\n")
#     return(NULL)
#   }
#   
#   # 3. Define LCA formula
#   formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                    Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # 4. Fit k = 2…6, collect stats
#   results <- lapply(2:6, function(k) {
#     m <- tryCatch(poLCA(formula, data = data, nclass = k, maxiter = 1000, na.rm = FALSE),
#                   error = function(e) NULL)
#     if (is.null(m)) return(NULL)
#     data.table(k     = k,
#                model = list(m),
#                AIC   = m$aic,
#                BIC   = m$bic,
#                G2    = m$Gsq,
#                X2    = m$Chisq)
#   })
#   results <- rbindlist(results, fill = TRUE)
#   if (nrow(results)==0) return(NULL)
#   
#   # 5. Majority‐rule selection
#   best_aic <- results[which.min(AIC), k]
#   best_bic <- results[which.min(BIC), k]
#   best_g2  <- results[which.min(G2), k]
#   best_x2  <- results[which.min(X2), k]
#   wins <- results[, .(wins = sum(k %in% c(best_aic, best_bic, best_g2, best_x2))), by = k]
#   best_k <- wins[which.max(wins), k]
#   best_model <- results[k==best_k, model][[1]]
#   cat(sprintf(
#     "→ %s: selected k = %d (AIC→%d, BIC→%d, G2→%d, X2→%d)\n",
#     output_prefix, best_k, best_aic, best_bic, best_g2, best_x2
#   ))
#   
#   # 6. Extract “signature” diseases (Pr ≥ 0.8)
#   probs <- best_model$probs
#   class_probs <- rbindlist(lapply(names(probs), function(var) {
#     data.table(
#       Disease     = var,
#       Class       = as.numeric(gsub("class\\s*|:", "", rownames(probs[[var]]))),
#       Probability = as.vector(probs[[var]][,1])
#     )
#   }))
#   sig <- class_probs[Probability >= 0.95]
#   diseases_by_class <- sig[, .(Diseases = paste(Disease, collapse = ", ")), by = Class]
#   
#   # 7. Save CSV
#   fwrite(diseases_by_class,
#          file = file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
#   cat("  • Saved CSV\n")
#   
#   # 8. Compute class proportions
#   props_dt <- as.data.table(table(Class = best_model$predclass))
#   setnames(props_dt, "N", "Count")
#   props_dt[, Class := as.numeric(Class)]
#   props_dt[, Proportion := Count / sum(Count)]
#   
#   # 9. Prepare pie‐chart labels
#   props_dt <- merge(props_dt, diseases_by_class, by = "Class", all.x = TRUE)
#   props_dt[, Label := paste0("Class ", Class, ":\n(", Diseases, ")")]
#   props_dt[, Label := str_wrap(Label, width = 25)]
#   
#   # 10. Plot pie‐chart with centered title
#   pie <- ggplot(props_dt, aes(x="", y=Proportion, fill=Label)) +
#     geom_col(color="white") +
#     coord_polar(theta="y") +
#     labs(title = output_prefix, fill = NULL) +
#     theme_void() +
#     theme(
#       plot.title  = element_text(hjust=0.5, vjust=0.5),
#       legend.text = element_text(size=8)
#     )
#   
#   # 11. Display in R
#   print(pie)
#   
#   # 12. Save PNG
#   ggsave(
#     filename = file.path(output_directory, paste0(output_prefix, "_PieChart.png")),
#     plot     = pie,
#     width    = 6, height = 6, dpi = 300, bg = "white"
#   )
#   cat("  • Saved pie chart\n\n")
#   
#   invisible(diseases_by_class)
# }
# 
# # === Regional Analysis ===
# 
# for (region_name in names(hdss_regions)) {
#   # 1. All years for this region
#   region_all <- master_dataset %>%
#     filter(hdss_name %in% hdss_regions[[region_name]])
#   
#   if (!all(req_cols %in% names(region_all))) {
#     stop("Missing disease columns in region ", region_name)
#   }
#   
#   run_lca_full(region_all %>% dplyr::select(all_of(req_cols)),
#                paste0(region_name, "_AllYears"))
#   
#   # 2. Then by Pre-COVID & COVID
#   for (period_name in names(period_labels)) {
#     reg_tmp <- region_all %>%
#       filter(yod %in% period_labels[[period_name]])
#     
#     run_lca_full(reg_tmp %>% dplyr::select(all_of(req_cols)),
#                  paste0(region_name, "_", period_name))
#   }
# }


### Regiond by Pre and Covid 

# ============================================================
# LCA by REGION × PERIOD (Pre_Covid vs Covid)
# - Run LCA separately within each (region, period)
# - For each REGION: produce ONE combined membership plot
#   with Pre-COVID and COVID side-by-side (split down the middle)
# - For each REGION: run multinomial regression within each period
#   (period term dropped because it's constant within-period)
# - Reference class in multinomial = SMALLEST class
# - Auto-drop covariates with <2 levels (prevents contrasts errors)
# ============================================================
# ============================================================
# LCA (majority rule) + Multinomial regression + Plots
# BY REGION x PERIOD (Pre-Covid vs Covid)
# - Run LCA separately within each (region, period)
# - Run multinomial within each (region, period) with SMALLEST class as reference
# - Drop covariates that have <2 levels in that subset (fixes contrasts error)
# - Produce:
#   (1) ONE membership plot per region with two panels: Covid (LEFT) | Pre-Covid (RIGHT)
#   (2) ONE forest plot per region with two panels: Covid (LEFT) | Pre-Covid (RIGHT)
# ============================================================


# ============================================================
# LOAD PACKAGES
# ============================================================
library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(brglm2) # Required for Firth's bias-reduced regression
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# ============================================================
# OUTPUT & SETUP
# ============================================================
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")
covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")
req_cols <- c(disease_cols, covariates)

# ============================================================
# FIX: Region Mapping (Dakar -> Dhaka -> South Asia)
# ============================================================
# Assumes master_dataset exists in your environment
if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[hdss_name %in% c("Dakar", "Dakar HDSS"), hdss_name := "Dhaka"]

region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro", "Chakaria", "Matlab", "Dhaka"),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)
# Safe update join (prevents region.x/region.y duplicates)
master_dataset[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(master_dataset$region))) # Verify mapping success

# ============================================================
# HELPER FUNCTIONS
# ============================================================

prep_covariates <- function(dt) {
  dt <- copy(dt)
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  for (v in c("Alcohol", "Tobacco")) {
    dt[, (v) := fifelse(get(v) %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                        fifelse(get(v) %in% c(0, "0", "No", "NO", "N"), "No", as.character(get(v))))]
    dt[, (v) := factor(get(v))]
    if (all(c("No", "Yes") %in% levels(dt[[v]]))) dt[, (v) := relevel(get(v), "No")]
  }
  
  dt[, marriage_status := factor(as.character(marriage_status))]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  dt[, period := factor(as.character(period))]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  dt[, age_group := factor(as.character(age_group))]
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  if (term == "sexMale") return("Sex: Male vs Female")
  if (startsWith(term, "age_group")) return(paste0("Age group: ", sub("^age_group", "", term), " vs 0-14"))
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  if (startsWith(term, "marriage_status")) return(paste0("Marital status: ", sub("^marriage_status", "", term), " vs Married"))
  if (startsWith(term, "period")) return(paste0("Period: ", sub("^period", "", term), " vs Pre-COVID"))
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original <- td$estimate
  td$conf.low_original <- td$conf.low
  td$conf.high_original <- td$conf.high
  td$estimate <- pmin(td$estimate, max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_trim(str_split(x, "\\s*,\\s*")[[1]])
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

# Keeps only covariates with >= 2 levels to prevent contrast errors
build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# ============================================================
# 1) LCA MAJORITY-RULE RUNNER (ROBUST)
# ============================================================
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  lca_dt <- dt[, ..disease_cols]
  lca_dt <- as.data.frame(lca_dt) %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0, 1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  results <- lapply(2:6, function(k) {
    m <- tryCatch(poLCA(f, data = lca_dt, nclass = k, maxiter = 500, na.rm = TRUE, verbose = FALSE),
                  error = function(e) NULL)
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged.")
  
  best_aic <- results[which.min(AIC), k]
  best_bic <- results[which.min(BIC), k]
  best_g2  <- results[which.min(G2), k]
  best_x2  <- results[which.min(X2), k]
  results[, wins := 0L]
  results[k == best_aic, wins := wins + 1L]
  results[k == best_bic, wins := wins + 1L]
  results[k == best_g2, wins := wins + 1L]
  results[k == best_x2, wins := wins + 1L]
  
  best_k <- results[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  fwrite(results[, .(k, AIC, BIC, G2, X2, wins)], 
         file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, results[k == best_k, wins]))
  
  # ROBUST: Clean class parsing to avoid NA keys
  probs <- best_model$probs
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    cls <- as.integer(gsub("[^0-9]", "", rownames(pm)))
    data.table(Disease = var, Class = cls, Probability = as.numeric(pm[, col_1]))
  }))
  class_probs <- class_probs[!is.na(Class) & Class > 0]
  setorder(class_probs, Class, -Probability)
  
  choose_diseases <- function(df, thr, mk) {
    df <- df[order(-Probability)]
    p <- df[Probability >= thr, Disease]
    if (length(p) < mk) p <- unique(c(p, df$Disease[1:min(mk, nrow(df))]))
    paste(p, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(Diseases = choose_diseases(.SD, sig_thr, min_k)), by = Class]
  setorder(diseases_by_class, Class)
  fwrite(diseases_by_class, file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  assignments <- assignments[!is.na(assignments)] # Remove NA assignments
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  
  # SAFE DATA.TABLE JOIN (prevents left_join NA-key crash)
  props <- diseases_by_class[props, on = "Class"]
  props[is.na(Diseases), Diseases := "—"]
  
  list(best_k = best_k, best_model = best_model, assignments = assignments,
       props = props, diseases_by_class = diseases_by_class, class_probs = class_probs)
}

# ============================================================
# 2) MULTINOMIAL RUNNER (Firth's Correction + Robust Tidy)
# ============================================================
run_multinom_lca_within_period <- function(dt, class_assignments, props, title_text, max_or = 50) {
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  # Use SMALLEST class as baseline (per your preference)
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  if (length(dyn_terms) == 0) {
    message("Skipping: no covariates vary."); return(NULL)
  }
  
  form <- as.formula(paste("LCA_Class ~", paste(dyn_terms, collapse = " + ")))
  
  # FIT: Firth's Bias-Reduced Regression (handles complete separation)
  mod <- tryCatch(
    brglm2::brmultinom(form, data = as.data.frame(dat), type = "AS_mean", trace = FALSE),
    error = function(e) {
      message("brmultinom failed, falling back to standard MLE.");
      nnet::multinom(form, data = as.data.frame(dat), trace = FALSE)
    }
  )
  
  # ROBUST TIDY: broom often returns NA column names for brmultinom
  td <- tryCatch(broom::tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95),
                 error = function(e) NULL)
  if (is.null(td)) { message("broom::tidy failed."); return(NULL) }
  
  na_nms <- is.na(names(td))
  if (any(na_nms)) names(td)[na_nms] <- paste0("V", seq_len(sum(na_nms)))
  if ("y.level" %in% names(td)) setnames(td, "y.level", "Class")
  
  # ✅ CRITICAL FIX: Comma for row subsetting in data.table/tibble
  td <- td[td$term != "(Intercept)" & !is.na(td$Class), ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- factor(ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS"),
                   levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0("Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n", props_df$Diseases)
  class_map <- setNames(props_df$Class_label, props_df$Class)
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  # PLOT
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) + geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50), limits = c(0.05, max_or * 1.05),
                  expand = expansion(mult = c(0.05, 0.05))) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1), guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
          strip.text = element_text(size = 10, face = "bold"),
          axis.text.y = element_text(size = 9, face = "bold"),
          axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
          panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
          legend.position = "bottom",
          strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0))
  
  if (any(td$capped, na.rm = TRUE)) {
    p <- p + geom_text(data = td[td$capped %in% TRUE],
                       aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
                       inherit.aes = FALSE, size = 4.2, color = "gray20", hjust = 1, fontface = "bold")
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# 3) MEMBERSHIP PLOT
# ============================================================
plot_membership_one_period <- function(props, title_text) {
  plot_df <- as.data.frame(props) %>%
    mutate(Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
           Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
           ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)"))
  
  lines <- paste0("Class ", plot_df$Class, ": ", plot_df$Diseases_wrapped,
                  " (", sprintf("%.2f", plot_df$ClassPercent), "%)")
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  plot_df$facet <- paste(vapply(chunks, paste, collapse = " | ", FUN.VALUE = character(1)), collapse = "\n")
  
  ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClassPercent)), vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Class membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
          strip.text = element_text(size = 10, face = "bold", hjust = 0),
          axis.text.x = element_text(angle = 45, hjust = 1, face = "bold"))
}

# ============================================================
# MAIN EXECUTION LOOP
# ============================================================
missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))
dt_all <- as.data.table(master_dataset)[, ..req_cols]

regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")
all_combined_membership_plots <- list()
all_combined_forest_plots <- list()

for (r in regions_to_run) {
  dt_r <- dt_all[region == r]
  if (nrow(dt_r) < 50) { message("Skipping region: ", r, " (n < 50)."); next }
  
  safe_region <- gsub("\\s+", "", r)
  base_prefix <- paste0("Region_", safe_region, "_PeriodSplit")
  
  # ---- PRE-COVID ----
  dt_pre <- dt_r[period == "Pre_Covid"]
  lca_pre <- mem_pre <- mn_pre <- NULL
  if (nrow(dt_pre) >= 50) {
    lca_pre <- run_lca_majority(dt_pre, paste0("Region_", safe_region, "_Pre_Covid"), sig_thr = 0.40, min_k = 2)
    mem_pre <- plot_membership_one_period(lca_pre$props, paste0(r, " — Pre-Covid"))
    mn_pre <- run_multinom_lca_within_period(dt_pre, lca_pre$assignments, lca_pre$props,
                                             paste0("Multinomial ORs — ", r, " (Pre-Covid)"), max_or = 50)
    if (!is.null(mn_pre)) fwrite(as.data.table(mn_pre$td), 
                                 file.path(output_directory, paste0("Region_", safe_region, "_Pre_Covid_Multinom_ORs.csv")))
  }
  
  # ---- COVID ----
  dt_cov <- dt_r[period == "Covid"]
  lca_cov <- mem_cov <- mn_cov <- NULL
  if (nrow(dt_cov) >= 50) {
    lca_cov <- run_lca_majority(dt_cov, paste0("Region_", safe_region, "_Covid"), sig_thr = 0.40, min_k = 2)
    mem_cov <- plot_membership_one_period(lca_cov$props, paste0(r, " — Covid"))
    mn_cov <- run_multinom_lca_within_period(dt_cov, lca_cov$assignments, lca_cov$props,
                                             paste0("Multinomial ORs — ", r, " (Covid)"), max_or = 50)
    if (!is.null(mn_cov)) fwrite(as.data.table(mn_cov$td), 
                                 file.path(output_directory, paste0("Region_", safe_region, "_Covid_Multinom_ORs.csv")))
  }
  
  # Placeholders
  if (is.null(mem_pre)) mem_pre <- ggplot() + theme_void() + ggtitle(paste0(r, " — Pre-Covid (skipped)")) + theme(plot.title = element_text(hjust = 0.5, color = "gray50"))
  if (is.null(mem_cov)) mem_cov <- ggplot() + theme_void() + ggtitle(paste0(r, " — Covid (skipped)")) + theme(plot.title = element_text(hjust = 0.5, color = "gray50"))
  
  # Combine & Save
  mem_combo <- mem_pre + mem_cov + plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(title = paste0("Latent Class Membership — ", r, " (Pre-Covid vs Covid)"),
                    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16)))
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")), mem_combo, width = 20, height = 7, dpi = 600)
  all_combined_membership_plots[[r]] <- mem_combo
  
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest + plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(title = paste0("Multinomial ORs by LCA Class — ", r, " (Pre-Covid vs Covid)"),
                      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16)))
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")), forest_combo, width = 26, height = 10, dpi = 600)
    all_combined_forest_plots[[r]] <- forest_combo
  } else if (!is.null(mn_pre)) all_combined_forest_plots[[r]] <- mn_pre$forest
  else if (!is.null(mn_cov)) all_combined_forest_plots[[r]] <- mn_cov$forest
  
  message("Processed region: ", r)
}

# ============================================================
# PRINT ALL COMBINED PLOTS
# ============================================================
cat("\n", strrep("=", 80), "\n")
cat("PRINTING ALL COMBINED PLOTS\n")
cat(strrep("=", 80), "\n")
for (r in names(all_combined_membership_plots)) { print(all_combined_membership_plots[[r]]) }
for (r in names(all_combined_forest_plots)) { if (!is.null(all_combined_forest_plots[[r]])) print(all_combined_forest_plots[[r]]) }
message("\nALL DONE ✅ Outputs saved in: ", output_directory)



















##########################
#Each HDSS
##########################

#_____________________________________________
# LCA (majority rule) + Multinomial regression + New plots
# RUN PER HDSS (each site separately)
# NOTE: region DROPPED from multinomial (constant within site anyway)
#_____________________________________________

# ============================================================
# LCA + Multinomial (Period-split)  --- PER HDSS
# Pre-Covid LEFT | Covid RIGHT (combined plots per HDSS)
# ============================================================



library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")

# IMPORTANT: add your HDSS column name here
# If your column is not called "HDSS", change it below to your actual variable
hdss_col <- "hdss_name"

req_cols <- unique(c(disease_cols, covariates, hdss_col))

# -----------------------------
# Helpers
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  if (startsWith(term, "period")) {
    lvl <- sub("^period", "", term)
    return(paste0("Period: ", lvl, " vs Pre-COVID"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

# keep only covariates that actually vary (>=2 levels)
build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# -----------------------------
# 1) LCA majority-rule runner
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  
  lca_dt <- dt[, ..disease_cols]
  
  lca_dt <- as.data.frame(lca_dt)
  lca_dt <- lca_dt %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 1000, na.rm = FALSE, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).",
                  output_prefix, best_k, wins[k == best_k, wins]))
  
  probs <- best_model$probs
  
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  setorder(class_probs, Class, -Probability)
  
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class, file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = assignments,
    props = props,
    diseases_by_class = diseases_by_class,
    class_probs = class_probs
  )
}

# -----------------------------
# 2) Membership plot (single period subset)
# -----------------------------
plot_membership_one_period <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClassPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Class membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

# -----------------------------
# 3) Multinomial regression + forest plot (within HDSS+period)
#    - baseline = smallest class
#    - drops covariates with <2 levels
# -----------------------------
run_multinom_lca_within_period <- function(dt, class_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  # baseline = smallest class
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  # candidate terms (NO region; period is constant inside subset so will be dropped anyway)
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("LCA_Class ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Class"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  # order terms in blocks
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# MAIN CODE - PER HDSS, combined period plots (Pre LEFT | Covid RIGHT)
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) {
  stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))
}

dt_all <- as.data.table(master_dataset)[, ..req_cols]

# --- list all HDSS values ---
if (!hdss_col %in% names(dt_all)) stop("HDSS column not found: ", hdss_col)
hdss_to_run <- sort(unique(as.character(dt_all[[hdss_col]])))

# Store all combined plots for printing at the end (optional)
all_combined_membership_plots <- list()
all_combined_forest_plots <- list()

for (h in hdss_to_run) {
  
  dt_h <- dt_all[get(hdss_col) == h]
  
  if (nrow(dt_h) < 50) {
    message("Skipping HDSS: ", h, " (n < 50).")
    next
  }
  
  safe_hdss <- gsub("[^A-Za-z0-9]+", "", h)
  base_prefix <- paste0("HDSS_", safe_hdss, "_PeriodSplit")
  
  # ---- PRE-COVID (LEFT) ----
  dt_pre <- dt_h[period == "Pre_Covid"]
  lca_pre <- NULL; mem_pre <- NULL; mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    lca_pre <- run_lca_majority(
      dt_pre,
      output_prefix = paste0("HDSS_", safe_hdss, "_Pre_Covid"),
      sig_thr = 0.40, min_k = 2
    )
    
    mem_pre <- plot_membership_one_period(
      lca_pre$props,
      title_text = paste0(h, " — Pre-Covid")
    )
    
    mn_pre <- run_multinom_lca_within_period(
      dt_pre, lca_pre$assignments, lca_pre$props,
      title_text = paste0("Multinomial ORs — ", h, " (Pre-Covid)"),
      max_or = 50
    )
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0("HDSS_", safe_hdss, "_Pre_Covid_Multinom_ORs.csv")))
    }
  } else {
    message("Skipping Pre-Covid for HDSS ", h, " (n < 50).")
  }
  
  # ---- COVID (RIGHT) ----
  dt_cov <- dt_h[period == "Covid"]
  lca_cov <- NULL; mem_cov <- NULL; mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    lca_cov <- run_lca_majority(
      dt_cov,
      output_prefix = paste0("HDSS_", safe_hdss, "_Covid"),
      sig_thr = 0.40, min_k = 2
    )
    
    mem_cov <- plot_membership_one_period(
      lca_cov$props,
      title_text = paste0(h, " — Covid")
    )
    
    mn_cov <- run_multinom_lca_within_period(
      dt_cov, lca_cov$assignments, lca_cov$props,
      title_text = paste0("Multinomial ORs — ", h, " (Covid)"),
      max_or = 50
    )
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0("HDSS_", safe_hdss, "_Covid_Multinom_ORs.csv")))
    }
  } else {
    message("Skipping Covid for HDSS ", h, " (n < 50).")
  }
  
  # ---- PLACEHOLDERS (if needed) ----
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() +
      theme_void() +
      ggtitle(paste0(h, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() +
      theme_void() +
      ggtitle(paste0(h, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # ---- COMBINED MEMBERSHIP PLOT (Pre LEFT | Covid RIGHT) ----
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("Latent Class Membership — ", h, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(
    file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
    mem_combo, width = 20, height = 7, dpi = 600, bg = "white"
  )
  
  all_combined_membership_plots[[h]] <- mem_combo
  
  # ---- COMBINED FOREST PLOT (if available) ----
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by LCA Class — ", h, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(
      file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
      forest_combo, width = 26, height = 10, dpi = 600, bg = "white"
    )
    
    all_combined_forest_plots[[h]] <- forest_combo
    
  } else if (!is.null(mn_pre)) {
    all_combined_forest_plots[[h]] <- mn_pre$forest
  } else if (!is.null(mn_cov)) {
    all_combined_forest_plots[[h]] <- mn_cov$forest
  }
  
  message("Processed HDSS: ", h)
}

# ============================================================
# PRINT ALL COMBINED PLOTS (optional)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING ALL COMBINED PLOTS (PER HDSS)\n")
cat(strrep("=", 80), "\n\n")

cat(paste0("\n", strrep("-", 80), "\n"))
cat("COMBINED MEMBERSHIP PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("-", 80), "\n\n")

for (h in names(all_combined_membership_plots)) {
  cat("\nHDSS:", h, "\n")
  print(all_combined_membership_plots[[h]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("COMBINED FOREST PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("=", 80), "\n\n")

for (h in names(all_combined_forest_plots)) {
  cat("\nHDSS:", h, "\n")
  print(all_combined_forest_plots[[h]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)
message("All combined plots have been printed to the R console.")

# ============================================================
# NOTE:
# - If your HDSS column is not called "HDSS", set hdss_col above accordingly.
# - If your period labels differ from "Pre_Covid" / "Covid", change them in the filters.
# ============================================================










# ============================================================
# RUN: PER HDSS
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))

dt_all <- as.data.table(master_dataset[, ..req_cols])

# list HDSS in your data
hdss_list <- sort(unique(na.omit(dt_all$hdss_name)))

for (h in hdss_list) {
  
  dt_h <- dt_all[hdss_name == h]
  
  if (nrow(dt_h) < 50) {
    message("Skipping HDSS: ", h, " (n < 50).")
    next
  }
  
  safe_h <- gsub("[^A-Za-z0-9]+", "_", h)
  output_prefix <- paste0("HDSS_", safe_h)
  
  # ---- LCA ----
  lca_out <- run_lca_majority(
    dt_h,
    output_prefix = output_prefix,
    sig_thr = 0.40,
    min_k  = 1
  )
  
  # ---- Membership plot ----
  p_membership <- plot_membership_bars(
    lca_out$props,
    output_prefix = output_prefix,
    title_text = paste0("Latent Class Membership — ", h)
  )
  
  # ---- Multinomial (NO region) ----
  mn_out <- run_multinom_lca(
    dt = dt_h,
    class_assignments = lca_out$assignments,
    props = lca_out$props,
    output_prefix = output_prefix,
    title_prefix = h,
    max_or = 50
  )
  
  print(p_membership)
  if (!is.null(mn_out)) print(mn_out$forest)
  print(mn_out$forest)
  
  message("DONE ✅ HDSS: ", h, " | Outputs prefix: ", output_prefix)
}

message("ALL DONE ✅ Outputs saved in: ", output_directory)


####################################
# With Periods
####################################

###############################################################
# LCA + Multinomial (Period-split) — PER REGION and PER HDSS
# Pre-Covid LEFT | Covid RIGHT (combined plots)
#
# Produces the SAME *type* of outputs/layout you used for PAM:
#   - *_ModelSelection.csv
#   - *_Disease_Classes.csv
#   - *_Multinom_ORs.csv   (if multinomial possible)
#   - Membership bars per period (png/pdf)
#   - Forest plot per period (png/pdf)   (if multinomial possible)
#   - Combined membership plot: Pre LEFT | Covid RIGHT (png/pdf)
#   - Combined forest plot:     Pre LEFT | Covid RIGHT (png/pdf) (if both exist)
#
# NOTE: You only need to set hdss_col correctly.
###############################################################

library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")

# IMPORTANT: set to your actual HDSS column name in master_dataset
hdss_col <- "hdss_name"

req_cols <- unique(c(disease_cols, covariates, hdss_col))

# -----------------------------
# Helpers
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# -----------------------------
# 1) LCA majority-rule runner
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  
  lca_dt <- dt[, ..disease_cols]
  lca_dt <- as.data.frame(lca_dt) %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 1000, na.rm = FALSE, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, wins[k == best_k, wins]))
  
  probs <- best_model$probs
  
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  setorder(class_probs, Class, -Probability)
  
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class, file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(best_k = best_k,
       best_model = best_model,
       assignments = assignments,
       props = props,
       diseases_by_class = diseases_by_class,
       class_probs = class_probs)
}

# -----------------------------
# 2) Membership plot (one subset)
# -----------------------------
plot_membership_one_period <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClassPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Class membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

# -----------------------------
# 3) Multinomial + forest (within subset)
# -----------------------------
run_multinom_lca_within_period <- function(dt, class_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("LCA_Class ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Class"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# CORE RUNNER: period-split within a subset
# ============================================================
run_period_split_for_subset <- function(dt_subset, subset_label, base_prefix) {
  
  # --- PRE (LEFT) ---
  dt_pre <- dt_subset[period == "Pre_Covid"]
  lca_pre <- mem_pre <- mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    pre_prefix <- paste0(base_prefix, "_Pre_Covid")
    
    lca_pre <- run_lca_majority(dt_pre, output_prefix = pre_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_pre <- plot_membership_one_period(lca_pre$props,
                                          title_text = paste0(subset_label, " — Pre-Covid"))
    
    # save period membership
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.png")),
           mem_pre, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.pdf")),
           mem_pre, width = 14, height = 6, bg = "white")
    
    mn_pre <- run_multinom_lca_within_period(dt_pre, lca_pre$assignments, lca_pre$props,
                                             title_text = paste0("Multinomial ORs — ", subset_label, " (Pre-Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0(pre_prefix, "_Multinom_ORs.csv")))
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.png")),
             mn_pre$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.pdf")),
             mn_pre$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Pre-Covid for ", subset_label, " (n < 50).")
  }
  
  # --- COVID (RIGHT) ---
  dt_cov <- dt_subset[period == "Covid"]
  lca_cov <- mem_cov <- mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    cov_prefix <- paste0(base_prefix, "_Covid")
    
    lca_cov <- run_lca_majority(dt_cov, output_prefix = cov_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_cov <- plot_membership_one_period(lca_cov$props,
                                          title_text = paste0(subset_label, " — Covid"))
    
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.png")),
           mem_cov, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.pdf")),
           mem_cov, width = 14, height = 6, bg = "white")
    
    mn_cov <- run_multinom_lca_within_period(dt_cov, lca_cov$assignments, lca_cov$props,
                                             title_text = paste0("Multinomial ORs — ", subset_label, " (Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0(cov_prefix, "_Multinom_ORs.csv")))
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.png")),
             mn_cov$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.pdf")),
             mn_cov$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Covid for ", subset_label, " (n < 50).")
  }
  
  # placeholders
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() + theme_void() +
      ggtitle(paste0(subset_label, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() + theme_void() +
      ggtitle(paste0(subset_label, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # combined membership
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("Latent Class Membership — ", subset_label, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
         mem_combo, width = 20, height = 7, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.pdf")),
         mem_combo, width = 20, height = 7, bg = "white")
  
  # combined forest (only if both exist)
  forest_combo <- NULL
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by LCA Class — ", subset_label, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
           forest_combo, width = 26, height = 10, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.pdf")),
           forest_combo, width = 26, height = 10, bg = "white")
  }
  
  list(mem_combo = mem_combo, forest_combo = forest_combo)
}

# ============================================================
# MAIN: run BOTH
#   A) Per REGION
#   B) Per HDSS
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))

dt_all <- as.data.table(master_dataset)[, ..req_cols]
if (!hdss_col %in% names(dt_all)) stop("HDSS column not found: ", hdss_col)

# --- store combined plots (optional printing) ---
combined_region_membership <- list()
combined_region_forest     <- list()
combined_hdss_membership   <- list()
combined_hdss_forest       <- list()

# -----------------------------
# A) PER REGION
# -----------------------------
regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

for (r in regions_to_run) {
  dt_r <- dt_all[region == r]
  if (nrow(dt_r) < 50) {
    message("Skipping region: ", r, " (n < 50).")
    next
  }
  
  safe_r <- gsub("\\s+", "", r)
  base_prefix <- paste0("Region_", safe_r, "_LCA_PeriodSplit")
  
  out <- run_period_split_for_subset(
    dt_subset   = dt_r,
    subset_label = r,
    base_prefix  = base_prefix
  )
  
  combined_region_membership[[r]] <- out$mem_combo
  combined_region_forest[[r]]     <- out$forest_combo
  
  message("DONE ✅ Region: ", r, " | Saved combined plots with prefix: ", base_prefix)
}

# -----------------------------
# B) PER HDSS
# -----------------------------
hdss_to_run <- sort(unique(na.omit(as.character(dt_all[[hdss_col]]))))

for (h in hdss_to_run) {
  dt_h <- dt_all[get(hdss_col) == h]
  if (nrow(dt_h) < 50) {
    message("Skipping HDSS: ", h, " (n < 50).")
    next
  }
  
  safe_h <- gsub("[^A-Za-z0-9]+", "", h)
  base_prefix <- paste0("HDSS_", safe_h, "_LCA_PeriodSplit")
  
  out <- run_period_split_for_subset(
    dt_subset    = dt_h,
    subset_label = h,
    base_prefix  = base_prefix
  )
  
  combined_hdss_membership[[h]] <- out$mem_combo
  combined_hdss_forest[[h]]     <- out$forest_combo
  
  message("DONE ✅ HDSS: ", h, " | Saved combined plots with prefix: ", base_prefix)
}

# ============================================================
# OPTIONAL PRINTING (Region + HDSS)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — REGIONS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_region_membership)) {
  cat("\nRegion:", nm, "\n")
  print(combined_region_membership[[nm]])
  if (!is.null(combined_region_forest[[nm]])) print(combined_region_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — HDSS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_hdss_membership)) {
  cat("\nHDSS:", nm, "\n")
  print(combined_hdss_membership[[nm]])
  if (!is.null(combined_hdss_forest[[nm]])) print(combined_hdss_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)
message("If your HDSS column differs, change: hdss_col <- \"hdss_name\"")



#################################
# With Firth's correction
#################################


library(data.table)
library(dplyr)
library(poLCA)
library(nnet)
library(brglm2) # Required for Firth's correction
library(broom)
library(ggplot2)
library(tidyr)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")

# IMPORTANT: set to your actual HDSS column name in master_dataset
hdss_col <- "hdss_name"

req_cols <- unique(c(disease_cols, covariates, hdss_col))

# -----------------------------
# Helpers
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco <- relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# -----------------------------
# 1) LCA majority-rule runner (Optimized for Speed)
# -----------------------------
run_lca_majority <- function(dt, output_prefix, sig_thr = 0.40, min_k = 2) {
  
  lca_dt <- dt[, ..disease_cols]
  lca_dt <- as.data.frame(lca_dt) %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, .))) %>%
    mutate(across(everything(), as.factor))
  
  if (nrow(lca_dt) < 50) stop("Insufficient rows for LCA (need >= 50).")
  
  f <- as.formula(paste0("cbind(", paste(disease_cols, collapse = ","), ") ~ 1"))
  
  # Reduced maxiter to 400 for speed without sacrificing accuracy
  results <- lapply(2:6, function(k) {
    m <- tryCatch(
      poLCA(f, data = lca_dt, nclass = k, maxiter = 400, na.rm = TRUE, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(m)) return(NULL)
    data.table(k = k, model = list(m), AIC = m$aic, BIC = m$bic, G2 = m$Gsq, X2 = m$Chisq)
  })
  
  results <- rbindlist(results, fill = TRUE)
  if (nrow(results) == 0) stop("No LCA models converged for k=2..6.")
  
  best_aic_k <- results[which.min(AIC), k]
  best_bic_k <- results[which.min(BIC), k]
  best_g2_k  <- results[which.min(G2),  k]
  best_x2_k  <- results[which.min(X2),  k]
  
  wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
  best_k <- wins[which.max(wins), k]
  best_model <- results[k == best_k, model][[1]]
  
  sel <- merge(results[, .(k, AIC, BIC, G2, X2)], wins, by = "k", all.x = TRUE)
  fwrite(sel, file.path(output_directory, paste0(output_prefix, "_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, wins[k == best_k, wins]))
  
  probs <- best_model$probs
  
  class_probs <- rbindlist(lapply(names(probs), function(var) {
    pm <- probs[[var]]
    col_1 <- if ("1" %in% colnames(pm)) "1" else colnames(pm)[1]
    data.table(
      Disease = var,
      Class = as.integer(gsub("class\\s*|:", "", rownames(pm))),
      Probability = as.numeric(pm[, col_1])
    )
  }))
  setorder(class_probs, Class, -Probability)
  
  choose_diseases_one_class <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_class <- class_probs[, .(
    Diseases = choose_diseases_one_class(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Class]
  setorder(diseases_by_class, Class)
  
  fwrite(diseases_by_class, file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv")))
  
  assignments <- best_model$predclass
  props <- as.data.table(table(Class = assignments))
  setnames(props, "N", "Count")
  props[, Class := as.integer(Class)]
  props[, ClassPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_class, by = "Class", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  
  list(best_k = best_k,
       best_model = best_model,
       assignments = assignments,
       props = props,
       diseases_by_class = diseases_by_class,
       class_probs = class_probs)
}

# -----------------------------
# 2) Membership plot (one subset)
# -----------------------------
plot_membership_one_period <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClassLabel = paste0("Class ", Class, " (", sprintf("%.2f", ClassPercent), "%)")
    )
  
  lines <- paste0(
    "Class ", plot_df$Class, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClassPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClassLabel), y = ClassPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClassPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Class membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClassPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

# -----------------------------
# 3) Multinomial + forest (with Firth's Correction)
# -----------------------------
run_multinom_lca_within_period <- function(dt, class_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, LCA_Class := as.integer(class_assignments)]
  dat <- dat[!is.na(LCA_Class)]
  
  smallest_class <- props[which.min(ClassPercent), Class]
  dat[, LCA_Class := factor(LCA_Class)]
  dat[, LCA_Class := relevel(LCA_Class, ref = as.character(smallest_class))]
  
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("LCA_Class ~", paste(dyn_terms, collapse = " + ")))
  
  # ⚡️ FIRTH'S CORRECTION (brglm2)
  # Falls back to nnet::multinom if brglm2 fails (e.g. perfect collinearity)
  mod <- tryCatch(
    brglm2::brmultinom(form, data = as.data.frame(dat), type = "AS_mean", trace = FALSE),
    error = function(e) {
      message("brglm2 failed (likely perfect separation), falling back to MLE.")
      nnet::multinom(form, data = as.data.frame(dat), trace = FALSE)
    }
  )
  
  # Robust tidying (converts immediately to data.table for speed)
  td <- tryCatch({
    as.data.table(broom::tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95))
  }, error = function(e) NULL)
  
  if (is.null(td) || nrow(td) == 0) return(NULL)
  
  # Standardize column names for plotting
  if ("y.level" %in% names(td)) setnames(td, "y.level", "Class")
  td <- td[td$term != "(Intercept)", ] # Row subset (comma required)
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Class_label <- paste0(
    "Class ", props_df$Class, " (", sprintf("%.2f", props_df$ClassPercent), "%):\n",
    props_df$Diseases
  )
  class_map <- setNames(props_df$Class_label, props_df$Class)
  
  td$Class <- factor(td$Class, levels = sort(unique(td$Class)))
  td$Class_label <- paste0("Class ", td$Class, ":\n", class_map[as.character(td$Class)])
  
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  # Plotting (Structure Unchanged)
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Class_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# CORE RUNNER: period-split within a subset
# ============================================================
run_period_split_for_subset <- function(dt_subset, subset_label, base_prefix) {
  
  # --- PRE (LEFT) ---
  dt_pre <- dt_subset[period == "Pre_Covid"]
  lca_pre <- mem_pre <- mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    pre_prefix <- paste0(base_prefix, "_Pre_Covid")
    
    lca_pre <- run_lca_majority(dt_pre, output_prefix = pre_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_pre <- plot_membership_one_period(lca_pre$props,
                                          title_text = paste0(subset_label, " — Pre-Covid"))
    
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.png")),
           mem_pre, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(pre_prefix, "_MembershipBars.pdf")),
           mem_pre, width = 14, height = 6, bg = "white")
    
    mn_pre <- run_multinom_lca_within_period(dt_pre, lca_pre$assignments, lca_pre$props,
                                             title_text = paste0("Multinomial ORs — ", subset_label, " (Pre-Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0(pre_prefix, "_Multinom_ORs.csv")))
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.png")),
             mn_pre$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(pre_prefix, "_Forest_ORs.pdf")),
             mn_pre$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Pre-Covid for ", subset_label, " (n < 50).")
  }
  
  # --- COVID (RIGHT) ---
  dt_cov <- dt_subset[period == "Covid"]
  lca_cov <- mem_cov <- mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    cov_prefix <- paste0(base_prefix, "_Covid")
    
    lca_cov <- run_lca_majority(dt_cov, output_prefix = cov_prefix, sig_thr = 0.40, min_k = 2)
    
    mem_cov <- plot_membership_one_period(lca_cov$props,
                                          title_text = paste0(subset_label, " — Covid"))
    
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.png")),
           mem_cov, width = 14, height = 6, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(cov_prefix, "_MembershipBars.pdf")),
           mem_cov, width = 14, height = 6, bg = "white")
    
    mn_cov <- run_multinom_lca_within_period(dt_cov, lca_cov$assignments, lca_cov$props,
                                             title_text = paste0("Multinomial ORs — ", subset_label, " (Covid)"),
                                             max_or = 50)
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0(cov_prefix, "_Multinom_ORs.csv")))
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.png")),
             mn_cov$forest, width = 18, height = 12, dpi = 600, bg = "white")
      ggsave(file.path(output_directory, paste0(cov_prefix, "_Forest_ORs.pdf")),
             mn_cov$forest, width = 18, height = 12, bg = "white")
    }
  } else {
    message("Skipping Covid for ", subset_label, " (n < 50).")
  }
  
  # placeholders
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() + theme_void() +
      ggtitle(paste0(subset_label, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() + theme_void() +
      ggtitle(paste0(subset_label, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # combined membership
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("Latent Class Membership — ", subset_label, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
         mem_combo, width = 20, height = 7, dpi = 600, bg = "white")
  ggsave(file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.pdf")),
         mem_combo, width = 20, height = 7, bg = "white")
  
  # combined forest (only if both exist)
  forest_combo <- NULL
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by LCA Class — ", subset_label, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
           forest_combo, width = 26, height = 10, dpi = 600, bg = "white")
    ggsave(file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.pdf")),
           forest_combo, width = 26, height = 10, bg = "white")
  }
  
  list(mem_combo = mem_combo, forest_combo = forest_combo)
}

# ============================================================
# MAIN: run BOTH
# ============================================================

# ---------------------------------------------------------------
# FIX: Rename Dakar to Dhaka and ensure South Asia mapping
# ---------------------------------------------------------------
if (exists("master_dataset")) {
  # 1. Rename
  master_dataset[hdss_name %in% c("Dakar", "Dakar HDSS"), hdss_name := "Dhaka"]
  
  # 2. Update Region Map (Dhaka -> South Asia)
  region_map <- data.table(
    hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                  "Siaya", "Harar", "Haramaya", "Kersa",
                  "Nanoro", "Chakaria", "Matlab", "Dhaka"),
    region = c(rep("Southern Africa", 4),
               rep("East Africa", 4),
               "West Africa",
               rep("South Asia", 3))
  )
  
  # 3. Apply map safely
  if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
  master_dataset[region_map, region := i.region, on = "hdss_name"]
  stopifnot(!any(is.na(master_dataset$region))) # Verify success
}

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))

dt_all <- as.data.table(master_dataset)[, ..req_cols]
if (!hdss_col %in% names(dt_all)) stop("HDSS column not found: ", hdss_col)

# --- store combined plots (optional printing) ---
combined_region_membership <- list()
combined_region_forest     <- list()
combined_hdss_membership   <- list()
combined_hdss_forest       <- list()

# -----------------------------
# A) PER REGION
# -----------------------------
regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

for (r in regions_to_run) {
  dt_r <- dt_all[region == r]
  if (nrow(dt_r) < 50) {
    message("Skipping region: ", r, " (n < 50).")
    next
  }
  
  safe_r <- gsub("\\s+", "", r)
  base_prefix <- paste0("Region_", safe_r, "_LCA_PeriodSplit")
  
  out <- run_period_split_for_subset(
    dt_subset   = dt_r,
    subset_label = r,
    base_prefix  = base_prefix
  )
  
  combined_region_membership[[r]] <- out$mem_combo
  combined_region_forest[[r]]     <- out$forest_combo
  
  message("DONE ✅ Region: ", r, " | Saved combined plots with prefix: ", base_prefix)
}

# -----------------------------
# B) PER HDSS
# -----------------------------

# ensure Dakar is renamed to Dhaka in your working table
dt_all[, hdss_name := as.character(hdss_name)]
dt_all[hdss_name %in% c("Dakar", "Dakar HDSS"), hdss_name := "Dhaka"]

hdss_to_run <- sort(unique(na.omit(as.character(dt_all[[hdss_col]]))))

for (h in hdss_to_run) {
  dt_h <- dt_all[get(hdss_col) == h]
  if (nrow(dt_h) < 50) {
    message("Skipping HDSS: ", h, " (n < 50).")
    next
  }
  
  safe_h <- gsub("[^A-Za-z0-9]+", "", h)
  base_prefix <- paste0("HDSS_", safe_h, "_LCA_PeriodSplit")
  
  out <- run_period_split_for_subset(
    dt_subset    = dt_h,
    subset_label = h,
    base_prefix  = base_prefix
  )
  
  combined_hdss_membership[[h]] <- out$mem_combo
  combined_hdss_forest[[h]]     <- out$forest_combo
  
  message("DONE ✅ HDSS: ", h, " | Saved combined plots with prefix: ", base_prefix)
}


# ============================================================
# SAFEGUARD: ENSURE DHAKA IS CORRECTLY MAPPED TO SOUTH ASIA
# ============================================================
# Run this once to lock the mapping in your working environment
if (!"region" %in% names(master_dataset)) master_dataset[, region := NA_character_]
master_dataset[hdss_name %in% c("Dakar", "Dakar HDSS"), hdss_name := "Dhaka"]

region_map <- data.table(
  hdss_name = c("Agincourt", "AHRI", "DIMAMO", "Karonga",
                "Siaya", "Harar", "Haramaya", "Kersa",
                "Nanoro","Dhaka", "Chakaria", "Matlab" ),
  region = c(rep("Southern Africa", 4),
             rep("East Africa", 4),
             "West Africa",
             rep("South Asia", 3))
)
# Safe update join (prevents region.x/region.y duplicates)
master_dataset[region_map, region := i.region, on = "hdss_name"]
stopifnot(!any(is.na(master_dataset$region))) # Halts if any HDSS is unmapped

cat("✅ Verified: Dhaka is correctly assigned to", 
    unique(master_dataset[hdss_name == "Dhaka", region]), "\n\n")

# ============================================================
# OPTIONAL PRINTING (Region + HDSS)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — REGIONS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_region_membership)) {
  cat("\nRegion:", nm, "\n")
  print(combined_region_membership[[nm]])
  if (!is.null(combined_region_forest[[nm]])) print(combined_region_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — HDSS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_hdss_membership)) {
  cat("\nHDSS:", nm, "\n")
  print(combined_hdss_membership[[nm]])
  if (!is.null(combined_hdss_forest[[nm]])) print(combined_hdss_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)
message("If your HDSS column differs, change: hdss_col <- \"hdss_name\"")

# ============================================================
# OPTIONAL PRINTING (Region + HDSS)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — REGIONS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_region_membership)) {
  cat("\nRegion:", nm, "\n")
  print(combined_region_membership[[nm]])
  if (!is.null(combined_region_forest[[nm]])) print(combined_region_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING COMBINED PLOTS — HDSS\n")
cat(strrep("=", 80), "\n\n")

for (nm in names(combined_hdss_membership)) {
  cat("\nHDSS:", nm, "\n")
  print(combined_hdss_membership[[nm]])
  if (!is.null(combined_hdss_forest[[nm]])) print(combined_hdss_forest[[nm]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)
message("If your HDSS column differs, change: hdss_col <- \"hdss_name\"")


# # Define Output Directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define Periods
# period_labels <- list(
#   "Pre-COVID" = c(2018, 2019),
#   "COVID"     = c(2020, 2021)
# )
# 
# # Define the disease columns
# req_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
#               "Cancer","COPD","Dimentia","KD","LD","Stroke")
# 
# # Helper Function: Run LCA + Pie‐Chart on any subset
# run_lca_full <- function(data, output_prefix) {
#   # 1. Clean & factorize
#   data <- data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0,1)), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # 2. Skip if too small
#   if (nrow(data) < 50) {
#     cat("Skipping", output_prefix, "- insufficient data.\n\n")
#     return(NULL)
#   }
#   
#   # 3. Define LCA formula
#   lca_formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                        Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # 4. Fit k = 2…6, collect stats
#   results <- lapply(2:6, function(k) {
#     m <- tryCatch(poLCA(lca_formula, data = data, nclass = k, maxiter = 1000, na.rm = FALSE),
#                   error = function(e) NULL)
#     if (is.null(m)) return(NULL)
#     data.table(
#       k     = k,
#       model = list(m),
#       AIC   = m$aic,
#       BIC   = m$bic,
#       G2    = m$Gsq,
#       X2    = m$Chisq
#     )
#   })
#   results <- rbindlist(results, fill = TRUE)
#   if (nrow(results) == 0) return(NULL)
#   
#   # 5. Majority‐rule selection
#   best_aic_k <- results[which.min(AIC), k]
#   best_bic_k <- results[which.min(BIC), k]
#   best_g2_k  <- results[which.min(G2), k]
#   best_x2_k  <- results[which.min(X2), k]
#   wins <- results[, .(wins = sum(k %in% c(best_aic_k, best_bic_k, best_g2_k, best_x2_k))), by = k]
#   best_k <- wins[which.max(wins), k]
#   best_model <- results[k == best_k, model][[1]]
#   
#   cat(sprintf("→ %s: selected k = %d (AIC→%d, BIC→%d, G2→%d, X2→%d)\n",
#               output_prefix, best_k, best_aic_k, best_bic_k, best_g2_k, best_x2_k))
#   
#   # 6. Extract “signature” diseases (Pr ≥ 0.8)
#   probs <- best_model$probs
#   class_probs <- rbindlist(lapply(names(probs), function(var) {
#     data.table(
#       Disease     = var,
#       Class       = as.numeric(gsub("class\\s*|:", "", rownames(probs[[var]]))),
#       Probability = as.vector(probs[[var]][,1])
#     )
#   }))
#   sig <- class_probs[Probability >= 0.95]
#   diseases_by_class <- sig[, .(Diseases = paste(Disease, collapse = ", ")), by = Class]
#   
#   # 7. Save CSV
#   fwrite(diseases_by_class,
#          file = file.path(output_directory,
#                           paste0(output_prefix, "_Disease_Classes.csv")))
#   cat("  • Saved CSV\n")
#   
#   # 8. Compute class proportions
#   props_dt <- as.data.table(table(Class = best_model$predclass))
#   setnames(props_dt, "N", "Count")
#   props_dt[, Class := as.numeric(Class)]
#   props_dt[, Proportion := Count / sum(Count)]
#   
#   # 9. Prepare pie‐chart labels
#   props_dt <- merge(props_dt, diseases_by_class, by = "Class", all.x = TRUE)
#   props_dt[, Label := paste0("Class ", Class, ":\n(", Diseases, ")")]
#   props_dt[, Label := str_wrap(Label, width = 25)]
#   
#   # 10. Plot pie‐chart with centered title
#   pie <- ggplot(props_dt, aes(x = "", y = Proportion, fill = Label)) +
#     geom_col(color = "white") +
#     coord_polar(theta = "y") +
#     labs(title = output_prefix, fill = NULL) +
#     theme_void() +
#     theme(
#       plot.title  = element_text(hjust = 0.5, vjust = 0.5),
#       legend.text = element_text(size = 8)
#     )
#   
#   # 11. Display in R
#   print(pie)
#   
#   # 12. Save PNG
#   ggsave(
#     filename = file.path(output_directory,
#                          paste0(output_prefix, "_PieChart.png")),
#     plot     = pie,
#     width    = 6, height = 6, dpi = 300, bg = "white"
#   )
#   cat("  • Saved pie chart\n\n")
#   
#   invisible(diseases_by_class)
# }
# 
# # === HDSS‐Site Analysis ===
# 
# # Get unique HDSS site names
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# for (hdss in hdss_sites) {
#   safe_name <- gsub("\\s+", "_", hdss)  # replace spaces with underscores
#   
#   # 1. All years for this HDSS
#   hdss_all <- master_dataset %>% filter(hdss_name == hdss)
#   if (!all(req_cols %in% names(hdss_all))) {
#     warning("Skipping ", hdss, ": missing disease columns.")
#   } else {
#     run_lca_full(
#       hdss_all %>% dplyr::select(all_of(req_cols)),
#       paste0(safe_name, "_AllYears")
#     )
#   }
#   
#   # 2. Then by Pre-COVID & COVID
#   for (period_name in names(period_labels)) {
#     hdss_period <- hdss_all %>% filter(yod %in% period_labels[[period_name]])
#     prefix     <- paste0(safe_name, "_", period_name)
#     run_lca_full(
#       hdss_period %>% dplyr::select(all_of(req_cols)),
#       prefix
#     )
#   }
# }


# 
# #######################
# #Overal and regional
# ######################
# 
# 
# # Load Required Libraries
# library(dplyr)
# library(poLCA)
# library(data.table)
# library(ggplot2)
# library(tidyr)
# 
# # Define Output Directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define Periods
# period_labels <- list("Pre-COVID" = c(2018, 2019), "COVID" = c(2020, 2021))
# 
# # Define HDSS Regions
# hdss_regions <- list(
#   "West Africa" = c("Dakar", "Nanoro"),
#   "East Africa" = c("Siaya", "Manyatta", "Harar", "Haramaya", "Kersa"),
#   "Southern Africa" = c("Agincourt", "DIMAMO", "AHRI", "Karonga"),
#   "South Asia" = c("Matlab", "Chakaria")
# )
# 
# # Helper Function: Run LCA Analysis
# run_lca <- function(data, output_prefix) {
#   # Ensure binary data and factors
#   data <- data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0, 1)), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # Skip if dataset is too small
#   if (nrow(data) < 50) {
#     cat("Skipping due to insufficient data.\n")
#     return(NULL)
#   }
#   
#   # Define LCA Formula
#   formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                    Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # Run LCA with 2–8 classes and select best model
#   lca_models <- lapply(2:8, function(k) {
#     tryCatch({
#       poLCA(formula, data = data, nclass = k, maxiter = 1000, na.rm = FALSE)
#     }, error = function(e) {
#       cat("Error with", k, "classes:", e$message, "\n")
#       NULL
#     })
#   })
#   
#   # Filter valid models
#   lca_models <- lca_models[!sapply(lca_models, is.null)]
#   if (length(lca_models) == 0) return(NULL)
#   
#   # Compare models based on BIC
#   lca_bics <- sapply(lca_models, function(model) model$bic)
#   best_model <- lca_models[[which.min(lca_bics)]]
#   
#   # Extract class probabilities
#   class_probs <- best_model$probs
#   class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#     data.table(
#       Disease = variable,
#       Class = rownames(class_probs[[variable]]),
#       Probability = as.vector(class_probs[[variable]][, 1])
#     )
#   }))
#   
#   # Clean and filter data
#   class_probs_long[, Class := gsub("class\\s*|:", "", Class)]
#   class_probs_long[, Class := as.numeric(Class)]
#   classified_diseases <- class_probs_long[Probability >= 0.8]
#   
#   # Group diseases by class
#   diseases_by_class <- classified_diseases[, .(
#     Diseases = paste(Disease, collapse = ", ")
#   ), by = Class]
#   
#   # Save results
#   output_csv <- file.path(output_directory, paste0(output_prefix, "_Disease_Classes.csv"))
#   fwrite(diseases_by_class, file = output_csv)
#   cat("Results saved to:", output_csv, "\n")
#   
#   return(diseases_by_class)
# }
# 
# # 1. LCA for the Full Dataset (Combined HDSS)
# cat("Running LCA for Full Dataset (Combined HDSS)...\n")
# for (period_name in names(period_labels)) {
#   # Filter data for the current period
#   full_data <- master_dataset %>%
#     filter(yod %in% period_labels[[period_name]]) %>%
#     dplyr::select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#   
#   # Check if the filtered data contains the expected columns
#   if (!all(c("TB", "HIV", "HPT", "HD", "DM", "Asthma", "Epilepsy", "Cancer", 
#              "COPD", "Dimentia", "KD", "LD", "Stroke") %in% colnames(full_data))) {
#     stop("One or more expected columns are missing in the filtered data.")
#   }
#   
#   # Run LCA for the current period
#   run_lca(full_data, paste0("Full_", period_name))
# }
# 
# # 2. LCA by Region
# # Ensure the correct dplyr library is used
# library(dplyr)
# 
# # Loop through each region and time period
# for (region_name in names(hdss_regions)) {
#   for (period_name in names(period_labels)) {
#     # Filter data for the current region and period
#     region_data <- master_dataset %>%
#       filter(hdss_name %in% hdss_regions[[region_name]], yod %in% period_labels[[period_name]]) %>%
#       dplyr::select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#     
#     # Validate the filtered dataset
#     if (!all(c("TB", "HIV", "HPT", "HD", "DM", "Asthma", "Epilepsy", "Cancer", 
#                "COPD", "Dimentia", "KD", "LD", "Stroke") %in% colnames(region_data))) {
#       stop(paste("One or more expected columns are missing for region:", region_name, 
#                  "and period:", period_name))
#     }
#     
#     # Run the LCA function on the filtered data
#     run_lca(region_data, paste0(region_name, "_", period_name))
#   }
# }
# 
# 
# 
# 
# 
# ############################
# #By hdss
# ############################
# 
# library(poLCA)
# 
# # Filter data for Agincourt HDSS
# agincourt_data <- master_dataset %>%
#   filter(hdss_name == "Agincourt") %>%
#   select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
# 
# # Replace NA values with 0 (assuming absence of disease)
# agincourt_data <- agincourt_data %>%
#   mutate(across(everything(), ~ ifelse(is.na(.), 0, .)))
# 
# # Convert data into a format suitable for poLCA
# lca_data <- agincourt_data
# 
# # Define the LCA model
# formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                  Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
# 
# # Run LCA with 2–5 classes and choose the best model
# lca_models <- lapply(2:8, function(k) {
#   poLCA(formula, data = lca_data, nclass = k, maxiter = 1000, na.rm = FALSE)
# })
# 
# # Compare models based on BIC
# lca_bics <- sapply(lca_models, function(model) model$bic)
# best_k <- which.min(lca_bics)
# best_model <- lca_models[[best_k]]
# 
# # Visualize class probabilities
# class_probs <- best_model$probs
# print(class_probs)
# 
# 
# # Reshape class probabilities into a long format
# # Reshape class probabilities into a long format
# class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#   data.table(
#     Disease = variable,
#     Class = rownames(class_probs[[variable]]),  # Class labels (e.g., class 1, class 2, etc.)
#     Probability = as.vector(class_probs[[variable]][, 1])  # Column 1 corresponds to Pr(1)
#   )
# }))
# 
# 
# # Clean the Class column by removing 'class ' and trailing ':'
# class_probs_long[, Class := gsub("class\\s*|:", "", Class)]  # Remove 'class ' and ':'
# class_probs_long[, Class := as.numeric(Class)]  # Convert cleaned values to numeric
# 
# # Verify the structure of the reshaped data
# print(class_probs_long)
# 
# # Plot heatmap of probabilities
# ggplot(class_probs_long, aes(x = factor(Class), y = Disease, fill = Probability)) +
#   geom_tile(color = "white") +
#   scale_fill_gradient(low = "yellow", high = "red") +
#   labs(
#     title = "Latent Class Probabilities for Diseases",
#     x = "Latent Class",
#     y = "Disease",
#     fill = "Probability"
#   ) +
#   theme_minimal() +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# 
# # Filter diseases with probabilities >= 80%
# classified_diseases <- class_probs_long[Probability >= 0.8]
# 
# # Group diseases by class
# diseases_by_class <- classified_diseases[, .(
#   Diseases = paste(Disease, collapse = ", ")
# ), by = Class]
# 
# # View the result
# print(diseases_by_class)
# 
# 
# ################
# # All Hdss
# ################
# 
# # library(poLCA)
# # library(data.table)
# # library(dplyr)
# # library(ggplot2)
# 
# # List of HDSS sites
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# # Folder to save plots
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Loop through each HDSS site
# results_list <- list()
# 
# for (hdss in hdss_sites) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset %>%
#     filter(hdss_name == hdss) %>%
#     dplyr::select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#   
#   # Replace NA values with 0 (assuming absence of disease)
#   hdss_data <- hdss_data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.), 0, .)))
#   
#   # Define the LCA model
#   formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                    Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # Run LCA with 2–8 classes and choose the best model
#   lca_models <- lapply(2:8, function(k) {
#     poLCA(formula, data = hdss_data, nclass = k, maxiter = 1000, na.rm = FALSE)
#   })
#   
#   # Compare models based on BIC
#   lca_bics <- sapply(lca_models, function(model) model$bic)
#   best_k <- which.min(lca_bics)
#   best_model <- lca_models[[best_k]]
#   
#   # Extract class probabilities
#   class_probs <- best_model$probs
#   
#   # Reshape class probabilities into a long format
#   class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#     data.table(
#       Disease = variable,
#       Class = rownames(class_probs[[variable]]),  # Class labels (e.g., class 1, class 2, etc.)
#       Probability = as.vector(class_probs[[variable]][, 1])  # Column 1 corresponds to Pr(1)
#     )
#   }))
#   
#   # Clean the Class column
#   class_probs_long[, Class := gsub("class\\s*|:", "", Class)]  # Remove 'class ' and ':'
#   class_probs_long[, Class := as.numeric(Class)]  # Convert cleaned values to numeric
#   
#   # Save class probabilities for this HDSS
#   results_list[[hdss]] <- list(
#     best_model = best_model,
#     class_probs_long = class_probs_long
#   )
#   
#   # Generate heatmap plot for the current HDSS
#   heatmap_plot <- ggplot(class_probs_long, aes(x = factor(Class), y = Disease, fill = Probability)) +
#     geom_tile(color = "white") +
#     scale_fill_gradient(low = "yellow", high = "red") +
#     labs(
#       title = paste("Latent Class Probabilities for Diseases (", hdss, ")", sep = ""),
#       x = "Latent Class",
#       y = "Disease",
#       fill = "Probability"
#     ) +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 45, hjust = 1))
#   
#   # Save heatmap
#   ggsave(
#     filename = file.path(output_directory, paste0("Heatmap_", hdss, ".png")),
#     plot = heatmap_plot,
#     width = 10, height = 8, dpi = 300, bg = 'white'
#   )
#   
#   # Filter diseases with probabilities >= 80%
#   classified_diseases <- class_probs_long[Probability >= 0.8]
#   
#   # Group diseases by class
#   diseases_by_class <- classified_diseases[, .(
#     Diseases = paste(Disease, collapse = ", ")
#   ), by = Class]
#   
#   # Save grouped diseases as a CSV
#   write.csv(
#     diseases_by_class,
#     file = file.path(output_directory, paste0("Disease_Classes_", hdss, ".csv")),
#     row.names = FALSE
#   )
# }
# 
# # Notify completion
# print("Latent Class Analysis completed for all HDSS sites.")
# 
# 
# # Initialize an empty list to store results for all HDSS sites
# all_hdss_results <- list()
# 
# for (hdss in hdss_sites) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset %>%
#     filter(hdss_name == hdss) %>%
#     dplyr::select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#   
#   # Replace NA values with 0 (assuming absence of disease)
#   hdss_data <- hdss_data %>%
#     mutate(across(everything(), ~ ifelse(is.na(.), 0, .)))
#   
#   # Define the LCA model
#   formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                    Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#   
#   # Run LCA with 2–8 classes and choose the best model
#   lca_models <- lapply(2:8, function(k) {
#     poLCA(formula, data = hdss_data, nclass = k, maxiter = 1000, na.rm = FALSE)
#   })
#   
#   # Compare models based on BIC
#   lca_bics <- sapply(lca_models, function(model) model$bic)
#   best_k <- which.min(lca_bics)
#   best_model <- lca_models[[best_k]]
#   
#   # Extract class probabilities
#   class_probs <- best_model$probs
#   
#   # Reshape class probabilities into a long format
#   class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#     data.table(
#       Disease = variable,
#       Class = rownames(class_probs[[variable]]),  # Class labels (e.g., class 1, class 2, etc.)
#       Probability = as.vector(class_probs[[variable]][, 1])  # Column 1 corresponds to Pr(1)
#     )
#   }))
#   
#   # Clean the Class column
#   class_probs_long[, Class := gsub("class\\s*|:", "", Class)]  # Remove 'class ' and ':'
#   class_probs_long[, Class := as.numeric(Class)]  # Convert cleaned values to numeric
#   
#   # Filter diseases with probabilities >= 80%
#   classified_diseases <- class_probs_long[Probability >= 0.8]
#   
#   # Group diseases by class
#   diseases_by_class <- classified_diseases[, .(
#     Diseases = paste(Disease, collapse = ", "),
#     HDSS = hdss  # Add the HDSS name for later identification
#   ), by = Class]
#   
#   # Append results to the list
#   all_hdss_results[[hdss]] <- diseases_by_class
# }
# 
# # Combine all HDSS results into a single data.table
# combined_results <- rbindlist(all_hdss_results)
# 
# # Save the combined results as a single CSV file
# output_combined_csv <- file.path(output_directory, "Combined_Disease_Classes_All_HDSS.csv")
# fwrite(combined_results, file = output_combined_csv)
# 
# # Notify completion
# print("Combined CSV file saved successfully!")
# 
# 
# library(networkD3)
# library(dplyr)
# library(tidyr)
# library(ggplot2)
# 
# 
# # Required Libraries
# library(dplyr)
# library(tidyr)
# library(ggplot2)
# library(ggalluvial)
# 
# # Prepare data for Sankey Diagram
# sankey_data <- combined_results %>%
#   mutate(
#     Disease_List = strsplit(Diseases, ",\\s*")  # Split diseases into individual diseases
#   ) %>%
#   unnest(Disease_List) %>%
#   rename(HDSS_Site = HDSS)  # Rename for clarity
# 
# # Convert data into long format suitable for Sankey
# sankey_long <- sankey_data %>%
#   group_by(HDSS_Site, Class, Disease_List) %>%
#   summarise(Count = n(), .groups = "drop") %>%
#   mutate(Source = paste("Class", Class),
#          Target = Disease_List)
# 
# # Create a Sankey Diagram using ggalluvial
# sankey_plot <- ggplot(sankey_long, aes(axis1 = Source, axis2 = Target, y = Count, fill = Source)) +
#   geom_alluvium(aes(fill = Source), width = 0.2, alpha = 0.7) +
#   geom_stratum(width = 0.4, fill = "gray", color = "black") +
#   geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
#   facet_wrap(~HDSS_Site, scales = "free_y") +
#   theme_minimal() +
#   labs(
#     title = "Disease Clusters by HDSS (Match disease to cluster)",
#     x = "Clusters and Diseases",
#     y = "Count",
#     fill = "Class"
#   ) +
#   theme(
#     plot.title = element_text(hjust = 0.5, face = "bold"),
#     strip.text = element_text(size = 10, face = "bold"),
#     axis.text.y = element_blank(),
#     axis.ticks = element_blank()
#   )
# 
# # Save the plot
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# output_file_path <- file.path(output_directory, "Sankey_Diagram_HDSS.png")
# ggsave(output_file_path, plot = sankey_plot, width = 20, height = 16, dpi = 300, bg = "white")
# 
# # Print the plot
# print(sankey_plot)
# 
# 
# ###################################
# #Covid and PreCovid LCA
# ###################################
# 
# # Required Libraries
# library(dplyr)
# library(poLCA)
# library(data.table)
# library(ggplot2)
# 
# # Define output directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define periods
# period_labels <- c("Pre-COVID" = c(2018, 2019), "COVID" = c(2020, 2021))
# 
# # List of HDSS sites
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# # Loop through each HDSS site and period
# results_list <- list()
# 
# for (hdss in hdss_sites) {
#   for (period_label in names(period_labels)) {
#     cat("\nProcessing:", hdss, "for period:", period_label, "\n")
#     
#     # Filter data for the current HDSS and period
#     hdss_data <- master_dataset %>%
#       filter(hdss_name == hdss, yod %in% period_labels[[period_label]]) %>%
#       dplyr::select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#     
#     # Replace NA values with 0 (assuming absence of disease) and ensure binary data
#     hdss_data <- hdss_data %>%
#       mutate(across(everything(), ~ ifelse(is.na(.) | !(. %in% c(0, 1)), 0, .)))
#     
#     # Ensure all variables are factors
#     hdss_data <- hdss_data %>%
#       mutate(across(everything(), as.factor))
#     
#     # Skip if dataset is too small
#     if (nrow(hdss_data) < 50) {
#       cat("Skipping", hdss, "for", period_label, "due to insufficient data.\n")
#       next
#     }
#     
#     # Define the LCA formula
#     formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                      Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#     
#     # Run LCA with 2–8 classes and choose the best model
#     lca_models <- lapply(2:8, function(k) {
#       tryCatch({
#         poLCA(formula, data = hdss_data, nclass = k, maxiter = 1000, na.rm = FALSE)
#       }, error = function(e) {
#         cat("Error for", hdss, "during", period_label, "with", k, "classes:", e$message, "\n")
#         NULL
#       })
#     })
#     
#     # Remove failed models
#     lca_models <- lca_models[!sapply(lca_models, is.null)]
#     
#     # Skip if no valid models
#     if (length(lca_models) == 0) {
#       cat("No valid models for", hdss, "during", period_label, "\n")
#       next
#     }
#     
#     # Compare models based on BIC
#     lca_bics <- sapply(lca_models, function(model) model$bic)
#     best_k <- which.min(lca_bics)
#     best_model <- lca_models[[best_k]]
#     cat("Best model for", hdss, "during", period_label, "has", best_k + 1, "classes.\n")
#     
#     # Extract class probabilities
#     class_probs <- best_model$probs
#     
#     # Reshape class probabilities into a long format
#     class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#       data.table(
#         Disease = variable,
#         Class = rownames(class_probs[[variable]]),  # Class labels (e.g., class 1, class 2, etc.)
#         Probability = as.vector(class_probs[[variable]][, 1])  # Column 1 corresponds to Pr(1)
#       )
#     }))
#     
#     # Clean the Class column
#     class_probs_long[, Class := gsub("class\\s*|:", "", Class)]  # Remove 'class ' and ':'
#     class_probs_long[, Class := as.numeric(Class)]  # Convert cleaned values to numeric
#     
#     # Save class probabilities for this HDSS and period
#     results_list[[paste(hdss, period_label, sep = "_")]] <- list(
#       best_model = best_model,
#       class_probs_long = class_probs_long
#     )
#     
#     # Generate heatmap plot for the current HDSS and period
#     heatmap_plot <- ggplot(class_probs_long, aes(x = factor(Class), y = Disease, fill = Probability)) +
#       geom_tile(color = "white") +
#       scale_fill_gradient(low = "yellow", high = "red") +
#       labs(
#         title = paste("Latent Class Probabilities for Diseases (", hdss, " - ", period_label, ")", sep = ""),
#         x = "Latent Class",
#         y = "Disease",
#         fill = "Probability"
#       ) +
#       theme_minimal() +
#       theme(axis.text.x = element_text(angle = 45, hjust = 1))
#     
#     # Save heatmap
#     ggsave(
#       filename = file.path(output_directory, paste0("Heatmap_", hdss, "_", period_label, ".png")),
#       plot = heatmap_plot,
#       width = 10, height = 8, dpi = 300, bg = 'white'
#     )
#     
#     # Filter diseases with probabilities >= 80%
#     classified_diseases <- class_probs_long[Probability >= 0.8]
#     
#     # Group diseases by class
#     diseases_by_class <- classified_diseases[, .(
#       Diseases = paste(Disease, collapse = ", ")
#     ), by = Class]
#     
#     # Save grouped diseases as a CSV
#     write.csv(
#       diseases_by_class,
#       file = file.path(output_directory, paste0("Disease_Classes_", hdss, "_", period_label, ".csv")),
#       row.names = FALSE
#     )
#   }
# }
# 
# # Notify completion
# cat("Latent Class Analysis completed for all HDSS sites and periods.")
# 
# 
# 
# # Required Libraries
# library(dplyr)
# library(tidyr)
# library(ggalluvial)
# library(ggplot2)
# library(data.table)
# 
# # Define output directory for Sankey plots
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/Plots/LCA_Sankey"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # List of HDSS sites
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# # Define periods
# period_labels <- list("Pre-COVID" = c(2018, 2019), "COVID" = c(2020, 2021))
# 
# # Loop through each HDSS site
# for (hdss in hdss_sites) {
#   sankey_data_list <- list()
#   
#   for (period_label in names(period_labels)) {
#     # Filter data for the current HDSS and period
#     hdss_data <- master_dataset %>%
#       filter(hdss_name == hdss, yod %in% period_labels[[period_label]]) %>%
#       select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#     
#     # Replace NA values with 0
#     hdss_data <- hdss_data %>%
#       mutate(across(everything(), ~ ifelse(is.na(.), 0, .)))
#     
#     # Skip if insufficient data
#     if (nrow(hdss_data) < 50) {
#       cat("Skipping", hdss, "for", period_label, "due to insufficient data.\n")
#       next
#     }
#     
#     # Define LCA model
#     formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                      Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#     
#     # Run LCA with 2–8 classes and select best model
#     lca_models <- lapply(2:8, function(k) {
#       tryCatch({
#         poLCA(formula, data = hdss_data, nclass = k, maxiter = 1000, na.rm = FALSE)
#       }, error = function(e) {
#         cat("Error in LCA for", hdss, period_label, ":", e$message, "\n")
#         NULL
#       })
#     })
#     
#     # Filter valid models
#     lca_models <- lca_models[!sapply(lca_models, is.null)]
#     if (length(lca_models) == 0) next  # Skip if no valid models
#     
#     lca_bics <- sapply(lca_models, function(model) model$bic)
#     best_model <- lca_models[[which.min(lca_bics)]]
#     
#     # Extract and prepare Sankey data
#     class_probs <- best_model$probs
#     class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#       data.table(
#         Disease = variable,
#         Class = rownames(class_probs[[variable]]),
#         Probability = as.vector(class_probs[[variable]][, 1])
#       )
#     }))
#     
#     # Clean and filter data
#     class_probs_long[, Class := gsub("class\\s*|:", "", Class)]
#     class_probs_long[, Class := as.numeric(Class)]
#     filtered_data <- class_probs_long[Probability >= 0.8]
#     sankey_data <- filtered_data %>%
#       select(Class, Disease) %>%
#       mutate(
#         Source = paste("Class", Class),
#         Target = Disease,
#         Period = period_label,
#         Count = 1
#       )
#     
#     # Aggregate counts
#     sankey_data <- sankey_data %>%
#       group_by(Source, Target, Period) %>%
#       summarise(Count = sum(Count), .groups = "drop")
#     
#     sankey_data_list[[period_label]] <- sankey_data
#   }
#   
#   # Combine Sankey data
#   combined_sankey_data <- bind_rows(sankey_data_list)
#   if (nrow(combined_sankey_data) == 0) {
#     cat("No data for Sankey diagrams for", hdss, "\n")
#     next
#   }
#   
#   # Modify the `Period` column to ensure "Pre-COVID" comes before "COVID"
#   combined_sankey_data$Period <- factor(combined_sankey_data$Period, levels = c("Pre-COVID", "COVID"))
#   
#   
#   # Validate data for Sankey plot
#   required_columns <- c("Source", "Target", "Period", "Count")
#   missing_columns <- setdiff(required_columns, colnames(combined_sankey_data))
#   if (length(missing_columns) > 0) {
#     stop(paste("Missing required columns in Sankey data:", paste(missing_columns, collapse = ", ")))
#   }
#   
#   # Plot Sankey diagram
#   sankey_plot <- ggplot(combined_sankey_data, aes(axis1 = Source, axis2 = Target, y = Count, fill = Source)) +
#     geom_alluvium(aes(fill = Source), width = 0.2, alpha = 0.7) +
#     geom_stratum(width = 0.4, fill = "gray", color = "black") +
#     geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
#     facet_wrap(~Period, ncol = 2) +  # Side-by-side layout
#     theme_minimal() +
#     labs(
#       title = paste("Disease Clusters by LCA for ", hdss, " (Pre-COVID vs. COVID)", sep = ""),
#       x = "Clusters and Diseases",
#       y = "Count",
#       fill = "Class"
#     ) +
#     theme(
#       plot.title = element_text(hjust = 0.5, face = "bold"),
#       strip.text = element_text(size = 10, face = "bold"),
#       axis.text.y = element_blank(),
#       axis.ticks = element_blank(),
#       panel.background = element_rect(fill = "white"),
#       legend.position = "bottom"
#     )
#   
#   # Save Sankey diagram
#   ggsave(
#     filename = file.path(output_directory, paste0("Sankey_LCA_", hdss, ".png")),
#     plot = sankey_plot,
#     width = 16, height = 8, dpi = 300, bg = "white"
#   )
#   
#   # Print the plot
#   print(sankey_plot)
# }
# 
# cat("Sankey diagrams created for Pre-COVID and COVID clusters for all HDSS sites.")
# 
# 
# # Required Libraries
# library(dplyr)
# library(tidyr)
# library(poLCA)
# library(data.table)
# 
# # Define output directory for CSV
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Clusters"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # List of HDSS sites
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# # Define periods
# period_labels <- list("Pre-COVID" = c(2018, 2019), "COVID" = c(2020, 2021))
# 
# # Initialize list to store results
# combined_results_list <- list()
# 
# # Loop through each HDSS and period
# for (hdss in hdss_sites) {
#   for (period_label in names(period_labels)) {
#     # Filter data for the current HDSS and period
#     hdss_data <- master_dataset %>%
#       filter(hdss_name == hdss, yod %in% period_labels[[period_label]]) %>%
#       select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke)
#     
#     # Replace NA values with 0
#     hdss_data <- hdss_data %>%
#       mutate(across(everything(), ~ ifelse(is.na(.), 0, .)))
#     
#     # Skip if insufficient data
#     if (nrow(hdss_data) < 50) {
#       cat("Skipping", hdss, "for", period_label, "due to insufficient data.\n")
#       next
#     }
#     
#     # Define LCA model
#     formula <- cbind(TB, HIV, HPT, HD, DM, Asthma, Epilepsy,
#                      Cancer, COPD, Dimentia, KD, LD, Stroke) ~ 1
#     
#     # Run LCA with 2–8 classes and select the best model
#     lca_models <- lapply(2:8, function(k) {
#       tryCatch({
#         poLCA(formula, data = hdss_data, nclass = k, maxiter = 1000, na.rm = FALSE)
#       }, error = function(e) {
#         cat("Error in LCA for", hdss, period_label, ":", e$message, "\n")
#         NULL
#       })
#     })
#     
#     lca_models <- lca_models[!sapply(lca_models, is.null)]
#     if (length(lca_models) == 0) next  # Skip if no valid models
#     
#     lca_bics <- sapply(lca_models, function(model) model$bic)
#     best_model <- lca_models[[which.min(lca_bics)]]
#     
#     # Extract class probabilities
#     class_probs <- best_model$probs
#     class_probs_long <- rbindlist(lapply(names(class_probs), function(variable) {
#       data.table(
#         Disease = variable,
#         Class = rownames(class_probs[[variable]]),
#         Probability = as.vector(class_probs[[variable]][, 1])
#       )
#     }))
#     
#     # Clean and filter data
#     class_probs_long[, Class := gsub("class\\s*|:", "", Class)]
#     class_probs_long[, Class := as.numeric(Class)]
#     classified_diseases <- class_probs_long[Probability >= 0.8]
#     
#     # Group diseases by class
#     diseases_by_class <- classified_diseases[, .(
#       Diseases = paste(Disease, collapse = ", "),
#       HDSS = hdss,
#       Period = period_label  # Ensure the Period is consistently labeled
#     ), by = Class]
#     
#     # Append results to the combined list
#     combined_results_list[[paste(hdss, period_label, sep = "_")]] <- diseases_by_class
#   }
# }
# 
# # Combine all results into a single data.table
# combined_results <- rbindlist(combined_results_list, use.names = TRUE, fill = TRUE)
# 
# # Save the combined results as a CSV file
# output_csv_path <- file.path(output_directory, "Disease_Clusters_PreCOVID_vs_COVID.csv")
# fwrite(combined_results, file = output_csv_path)
# 
# # Notify completion
# cat("CSV file created successfully:", output_csv_path)



















# #________________________________________________
# #PAM Clustering
# #________________________________________________
# 
# 
# ######################
# #Overal Combined hdss
# ######################
# 
# # Load Required Libraries
# library(cluster)
# library(dplyr)
# library(tidyr)
# library(ggplot2)
# library(ggalluvial)
# library(patchwork)
# 
# # Define the output directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/PAM"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define the time periods
# time_periods <- list(
#   "Pre-COVID" = c(2018, 2019),
#   "COVID" = c(2020, 2021)
# )
# 
# # Prepare combined HDSS data
# combined_hdss_data <- master_dataset %>%
#   select(yod, hdss_name, TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD,
#          Dimentia, KD, LD, Stroke) %>%
#   mutate(across(-c(yod, hdss_name), ~ ifelse(is.na(.), 0, .))) %>%
#   mutate(across(-c(yod, hdss_name), as.factor))
# 
# # Store results for combined HDSS
# pam_combined_results <- list()
# 
# # Loop through each time period
# for (period_name in names(time_periods)) {
#   period_years <- time_periods[[period_name]]
#   
#   # Filter data for the current period
#   period_data <- combined_hdss_data %>%
#     filter(yod %in% period_years) %>%
#     select(-yod, -hdss_name)
#   
#   # If there is insufficient data, skip
#   if (nrow(period_data) < 2) {
#     cat("Skipping period:", period_name, "due to insufficient data.\n")
#     next
#   }
#   
#   # Compute Gower distance matrix
#   gower_dist <- daisy(period_data, metric = "gower")
#   
#   # Determine the optimal number of clusters using silhouette method
#   silhouette_widths <- sapply(2:8, function(k) {
#     pam_result <- pam(gower_dist, k)
#     mean(silhouette(pam_result$clustering, gower_dist)[, 3])
#   })
#   optimal_k <- which.max(silhouette_widths) + 1  # Adjusting index for k values
#   
#   # Perform PAM clustering with the optimal number of clusters
#   pam_results <- pam(gower_dist, k = optimal_k)
#   
#   # Add cluster assignments to the original data
#   period_data <- period_data %>%
#     mutate(Cluster = pam_results$clustering)
#   
#   # Summarize diseases within each cluster
#   disease_clusters <- period_data %>%
#     pivot_longer(cols = -Cluster, names_to = "Disease", values_to = "Presence") %>%
#     filter(Presence == 1) %>%  # Only include diseases that are present
#     group_by(Cluster) %>%
#     summarise(Diseases = paste(unique(Disease), collapse = ", "), .groups = "drop") %>%
#     mutate(Period = period_name)
#   
#   # Append results to the combined list
#   pam_combined_results[[period_name]] <- disease_clusters
# }
# 
# # Combine all period results into one data frame
# final_pam_results <- bind_rows(pam_combined_results)
# 
# # Save the results to a CSV file
# output_file_path <- file.path(output_directory, "PAM_Combined_Historical_Results.csv")
# write.csv(final_pam_results, file = output_file_path, row.names = FALSE)
# 
# # Print confirmation message
# cat("PAM clustering results for all HDSS combined saved to:", output_file_path, "\n")
# 
# # Prepare data for Sankey Diagram
# sankey_data <- final_pam_results %>%
#   separate_rows(Diseases, sep = ", ") %>%  # Split diseases into individual rows
#   mutate(Cluster = paste("Cluster", Cluster))  # Add 'Cluster' prefix for clarity
# 
# # Add a `Count` column for visualization
# sankey_data <- sankey_data %>%
#   group_by(Period, Cluster, Diseases) %>%
#   summarise(Count = n(), .groups = "drop")  # Count the number of occurrences
# 
# # Create two separate datasets for Pre-COVID and COVID
# sankey_data_pre <- sankey_data %>%
#   filter(Period == "Pre-COVID") %>%
#   mutate(Period_Label = "Pre-COVID")
# 
# sankey_data_post <- sankey_data %>%
#   filter(Period == "COVID") %>%
#   mutate(Period_Label = "COVID")
# 
# # Function to create a Sankey diagram for a given dataset and title
# create_sankey <- function(data, title) {
#   ggplot(data, aes(axis1 = Cluster, axis2 = Diseases, y = Count, fill = Cluster)) +
#     geom_alluvium(aes(fill = Cluster), width = 0.2, alpha = 0.7) +
#     geom_stratum(width = 0.4, fill = "gray", color = "black") +
#     geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3, check_overlap = TRUE) +
#     theme_minimal(base_size = 12) +
#     labs(
#       title = title,
#       x = "Clusters and Diseases",
#       y = "Count",
#       fill = "Cluster"
#     ) +
#     theme(
#       plot.background = element_rect(fill = "white", color = NA),
#       panel.background = element_rect(fill = "white", color = NA),
#       plot.title = element_text(hjust = 0.5, face = "bold"),
#       axis.text.y = element_blank(),
#       axis.ticks = element_blank(),
#       legend.position = "none"
#     )
# }
# 
# # Create Sankey diagrams for Pre-COVID and COVID
# pre_plot <- create_sankey(sankey_data_pre, "Pre-COVID")
# post_plot <- create_sankey(sankey_data_post, "COVID")
# 
# # Combine the plots side by side using patchwork
# combined_plot <- (pre_plot | post_plot) + 
#   plot_layout(guides = "collect") &  # Collect legends into one
#   theme(legend.position = "bottom")
# 
# # Save the combined Sankey diagram
# sankey_output_file <- file.path(output_directory, "Combined_Sankey_Diagram_All_HDSS.png")
# ggsave(
#   filename = sankey_output_file,
#   plot = combined_plot,
#   width = 16, height = 8, dpi = 300
# )
# 
# # Print confirmation message
# cat("Sankey diagrams for all HDSS combined saved to:", sankey_output_file, "\n")
# 
# 
# ######################
# #By hdss regions
# #####################
# 
# 
# # Load Required Libraries
# library(cluster)
# library(dplyr)
# library(tidyr)
# library(ggplot2)
# library(ggalluvial)
# library(patchwork)
# 
# # Define the output directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/PAM_By_Regions"
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # Define HDSS regions
# hdss_regions <- list(
#   "West Africa" = c("Dakar", "Nanoro"),
#   "East Africa" = c("Siaya", "Manyatta", "Harar", "Haramaya", "Kersa"),
#   "Southern Africa" = c("Agincourt", "DIMAMO", "AHRI", "Karonga"),
#   "South Asia" = c("Matlab", "Chakaria")
# )
# 
# # Define the time periods
# time_periods <- list(
#   "Pre-COVID" = c(2018, 2019),
#   "COVID" = c(2020, 2021)
# )
# 
# # Initialize a list to store results for each region
# pam_region_results <- list()
# 
# # Loop through each region
# for (region_name in names(hdss_regions)) {
#   hdss_sites <- hdss_regions[[region_name]]
#   
#   # Filter data for the current region
#   region_data <- master_dataset %>%
#     filter(hdss_name %in% hdss_sites) %>%
#     select(yod, TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke) %>%
#     mutate(across(-yod, ~ ifelse(is.na(.), 0, .))) %>%
#     mutate(across(-yod, as.factor))
#   
#   # Loop through each time period
#   for (period_name in names(time_periods)) {
#     period_years <- time_periods[[period_name]]
#     
#     # Filter data for the current time period
#     period_data <- region_data %>%
#       filter(yod %in% period_years) %>%
#       select(-yod)
#     
#     # Skip if insufficient data
#     if (nrow(period_data) < 2) {
#       cat("Skipping", region_name, "for", period_name, "due to insufficient data.\n")
#       next
#     }
#     
#     # Compute Gower distance matrix
#     gower_dist <- daisy(period_data, metric = "gower")
#     
#     # Determine the optimal number of clusters using silhouette method
#     silhouette_widths <- sapply(2:8, function(k) {
#       pam_result <- pam(gower_dist, k)
#       mean(silhouette(pam_result$clustering, gower_dist)[, 3])
#     })
#     optimal_k <- which.max(silhouette_widths) + 1  # Adjusting index for k values
#     
#     # Perform PAM clustering with the optimal number of clusters
#     pam_results <- pam(gower_dist, k = optimal_k)
#     
#     # Add cluster assignments to the data
#     period_data <- period_data %>%
#       mutate(Cluster = pam_results$clustering)
#     
#     # Summarize diseases within each cluster
#     disease_clusters <- period_data %>%
#       pivot_longer(cols = -Cluster, names_to = "Disease", values_to = "Presence") %>%
#       filter(Presence == 1) %>%  # Only include diseases that are present
#       group_by(Cluster) %>%
#       summarise(Diseases = paste(unique(Disease), collapse = ", "), .groups = "drop") %>%
#       mutate(Region = region_name, Period = period_name)
#     
#     # Append results to the region-specific list
#     pam_region_results[[paste(region_name, period_name, sep = "_")]] <- disease_clusters
#   }
# }
# 
# # Combine all region results into one data frame
# final_region_results <- bind_rows(pam_region_results)
# 
# # Save the results to a CSV file in the 'PAM_By_Regions' folder
# output_csv <- file.path(output_directory, "PAM_Clusters_By_Regions.csv")
# write.csv(final_region_results, file = output_csv, row.names = FALSE)
# 
# # Print confirmation message
# cat("PAM clustering results by region saved to:", output_csv, "\n")
# 
# # Prepare data for Sankey Diagram
# sankey_data <- final_region_results %>%
#   separate_rows(Diseases, sep = ", ") %>%  # Split diseases into individual rows
#   mutate(Cluster = paste("Cluster", Cluster))  # Add 'Cluster' prefix for clarity
# 
# # Add a `Count` column for visualization
# sankey_data <- sankey_data %>%
#   group_by(Region, Period, Cluster, Diseases) %>%
#   summarise(Count = n(), .groups = "drop")  # Count the number of occurrences
# 
# # Function to create a Sankey diagram for a given dataset and title
# create_sankey <- function(data, title) {
#   ggplot(data, aes(axis1 = Cluster, axis2 = Diseases, y = Count, fill = Cluster)) +
#     geom_alluvium(aes(fill = Cluster), width = 0.2, alpha = 0.7) +
#     geom_stratum(width = 0.4, fill = "gray", color = "black") +
#     geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3, check_overlap = TRUE) +
#     theme_minimal(base_size = 12) +
#     labs(
#       title = title,
#       x = "Clusters and Diseases",
#       y = "Count",
#       fill = "Cluster"
#     ) +
#     theme(
#       plot.background = element_rect(fill = "white", color = NA),
#       panel.background = element_rect(fill = "white", color = NA),
#       plot.title = element_text(hjust = 0.5, face = "bold"),
#       axis.text.y = element_blank(),
#       axis.ticks = element_blank(),
#       legend.position = "none"
#     )
# }
# 
# # Create Sankey diagrams for each region
# for (region_name in names(hdss_regions)) {
#   region_pre_data <- sankey_data %>% filter(Region == region_name, Period == "Pre-COVID")
#   region_post_data <- sankey_data %>% filter(Region == region_name, Period == "COVID")
#   
#   pre_plot <- create_sankey(region_pre_data, paste(region_name, "- Pre-COVID"))
#   post_plot <- create_sankey(region_post_data, paste(region_name, "- COVID"))
#   
#   # Combine the plots side by side using patchwork
#   combined_plot <- (pre_plot | post_plot) + 
#     plot_layout(guides = "collect") &  # Collect legends into one
#     theme(legend.position = "bottom")
#   
#   # Save the combined plot
#   output_plot_path <- file.path(output_directory, 
#                                 paste0(region_name, "_Combined_Sankey.png"))
#   ggsave(
#     filename = output_plot_path,
#     plot = combined_plot,
#     width = 16, height = 8, dpi = 300
#   )
#   
#   # Print the combined plot for immediate visualization
#   print(combined_plot)
# }
# 
# cat("PAM clustering and Sankey diagrams by region completed successfully!\n")
# 
# 
# 
# 
# 
# 
# ###################
# #By Hdss
# ###################
# 
# 
# # Required Libraries
# library(cluster)
# library(dplyr)
# library(ggplot2)
# library(factoextra)
# 
# 
# 
# # List to store Sankey plots and dominant diseases
# results_list <- list()
# 
# # Get unique HDSS sites
# hdss_sites <- unique(master_dataset$hdss_name)
# 
# 
# # List to store Sankey plots
# sankey_plots <- list()
# 
# # Loop through each HDSS
# for (hdss in hdss_sites) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset %>%
#     filter(hdss_name == hdss) %>%
#     select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke) %>%
#     mutate(across(everything(), ~ ifelse(is.na(.), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # Compute Gower distance matrix
#   gower_dist <- daisy(hdss_data, metric = "gower")
#   
#   # Determine the optimal number of clusters
#   silhouette_widths <- sapply(2:8, function(k) {
#     pam_result <- pam(gower_dist, k)
#     mean(silhouette(pam_result$clustering, gower_dist)[, 3])
#   })
#   
#   # Choose the best k based on silhouette method
#   optimal_k <- which.max(silhouette_widths)
#   
#   # Perform PAM clustering with the optimal number of clusters
#   pam_results <- pam(gower_dist, k = optimal_k)
#   
#   # Add cluster assignments to the data
#   hdss_data <- hdss_data %>%
#     mutate(Cluster = factor(pam_results$clustering))
#   
#   # Prepare the data for Sankey Diagram
#   sankey_data <- hdss_data %>%
#     pivot_longer(cols = -Cluster, names_to = "Disease", values_to = "Presence") %>%
#     filter(Presence == 1) %>%
#     group_by(Cluster, Disease) %>%
#     summarise(Count = n(), .groups = "drop") %>%
#     mutate(Source = paste("Cluster", Cluster),
#            Target = Disease)
#   
#   # Generate the Sankey Diagram for the current HDSS
#   sankey_plot <- ggplot(sankey_data, aes(axis1 = Source, axis2 = Target, y = Count, fill = Source)) +
#     geom_alluvium(aes(fill = Source), width = 0.2, alpha = 0.7) +
#     geom_stratum(width = 0.4, fill = "gray", color = "black") +
#     geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
#     theme_minimal(base_size = 10) +
#     labs(
#       title = hdss,
#       x = "Clusters and Diseases",
#       y = "Count",
#       fill = "Cluster"
#     ) +
#     theme(
#       plot.title = element_text(hjust = 0.5, face = "bold", size = 12),
#       strip.text = element_text(size = 10, face = "bold"),
#       axis.text.y = element_blank(),
#       axis.ticks = element_blank(),
#       panel.background = element_rect(fill = "white"),
#       plot.background = element_rect(fill = "white"),
#       legend.position = "right"  # Position the legend on the right
#     )
#   
#   # Add the plot to the list
#   sankey_plots[[hdss]] <- sankey_plot
# }
# 
# 
# # Combine all Sankey plots into a single grid with one legend
# combined_sankey_plot <- wrap_plots(sankey_plots, ncol = 4) & theme(legend.position = "right")
# 
# # Save the combined plot
# output_file_path <- file.path(output_directory, "Combined_Sankey_Diagrams.png")
# ggsave(output_file_path, plot = combined_sankey_plot, width = 16, height = 12, dpi = 300, bg = "white")
# 
# # Display the plot
# print(combined_sankey_plot)
# 
# 
# 
# # Required Libraries
# library(dplyr)
# library(tidyr)
# library(cluster)
# 
# # Define the output directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/PAM"
# 
# # Create the folder 'PAM' if it doesn't exist
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # List to store results for all HDSS
# pam_combined_results <- list()
# 
# # Loop through each HDSS site
# for (hdss in hdss_sites) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset %>%
#     filter(hdss_name == hdss) %>%
#     select(TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke) %>%
#     mutate(across(everything(), ~ ifelse(is.na(.), 0, .))) %>%
#     mutate(across(everything(), as.factor))
#   
#   # Compute Gower distance matrix
#   gower_dist <- daisy(hdss_data, metric = "gower")
#   
#   # Determine the optimal number of clusters using silhouette method
#   silhouette_widths <- sapply(2:8, function(k) {
#     pam_result <- pam(gower_dist, k)
#     mean(silhouette(pam_result$clustering, gower_dist)[, 3])
#   })
#   optimal_k <- which.max(silhouette_widths)
#   
#   # Perform PAM clustering with the optimal number of clusters
#   pam_results <- pam(gower_dist, k = optimal_k)
#   
#   # Add cluster assignments to the original data
#   hdss_data <- hdss_data %>%
#     mutate(Cluster = pam_results$clustering)
#   
#   # Summarize diseases within each cluster
#   disease_clusters <- hdss_data %>%
#     pivot_longer(cols = -Cluster, names_to = "Disease", values_to = "Presence") %>%
#     filter(Presence == 1) %>%  # Only include diseases that are present
#     group_by(Cluster) %>%
#     summarise(Diseases = paste(unique(Disease), collapse = ", "), .groups = "drop") %>%
#     mutate(HDSS = hdss)
#   
#   # Append results to the combined list
#   pam_combined_results[[hdss]] <- disease_clusters
# }
# 
# # Combine all HDSS results into one data frame
# final_pam_results <- bind_rows(pam_combined_results)
# 
# # Save the results to a CSV file in the 'PAM' folder
# output_file_path <- file.path(output_directory, "PAM_Combined_Results.csv")
# write.csv(final_pam_results, file = output_file_path, row.names = FALSE)
# 
# # Print confirmation message
# cat("PAM clustering results saved to:", output_file_path)
# 
# 
# 
# 
# #############################################
# #PAM Covid vs PreCovid
# ##############################################
# 
# # Required Libraries
# library(dplyr)
# library(tidyr)
# library(cluster)
# 
# # Define the output directory
# output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/PAM"
# 
# # Create the folder 'PAM' if it doesn't exist
# if (!dir.exists(output_directory)) {
#   dir.create(output_directory, recursive = TRUE)
# }
# 
# # List to store results for all HDSS and periods
# pam_combined_results <- list()
# 
# # Define the time periods
# time_periods <- list(
#   "Pre_Covid" = c(2018, 2019),
#   "Covid" = c(2020, 2021)
# )
# 
# # Loop through each HDSS site
# for (hdss in hdss_sites) {
#   # Filter data for the current HDSS
#   hdss_data <- master_dataset %>%
#     filter(hdss_name == hdss) %>%
#     select(yod, TB, HIV, HPT, HD, DM, Asthma, Epilepsy, Cancer, COPD, Dimentia, KD, LD, Stroke) %>%
#     mutate(across(-yod, ~ ifelse(is.na(.), 0, .))) %>%
#     mutate(across(-yod, as.factor))
#   
#   # Loop through each time period
#   for (period_name in names(time_periods)) {
#     period_years <- time_periods[[period_name]]
#     
#     # Filter data for the current time period
#     period_data <- hdss_data %>%
#       filter(yod %in% period_years) %>%
#       select(-yod)
#     
#     # If there is insufficient data, skip
#     if (nrow(period_data) < 2) next
#     
#     # Compute Gower distance matrix
#     gower_dist <- daisy(period_data, metric = "gower")
#     
#     # Determine the optimal number of clusters using silhouette method
#     silhouette_widths <- sapply(2:8, function(k) {
#       pam_result <- pam(gower_dist, k)
#       mean(silhouette(pam_result$clustering, gower_dist)[, 3])
#     })
#     optimal_k <- which.max(silhouette_widths) + 1  # Adjusting index for k values
#     
#     # Perform PAM clustering with the optimal number of clusters
#     pam_results <- pam(gower_dist, k = optimal_k)
#     
#     # Add cluster assignments to the original data
#     period_data <- period_data %>%
#       mutate(Cluster = pam_results$clustering)
#     
#     # Summarize diseases within each cluster
#     disease_clusters <- period_data %>%
#       pivot_longer(cols = -Cluster, names_to = "Disease", values_to = "Presence") %>%
#       filter(Presence == 1) %>%  # Only include diseases that are present
#       group_by(Cluster) %>%
#       summarise(Diseases = paste(unique(Disease), collapse = ", "), .groups = "drop") %>%
#       mutate(HDSS = hdss, Period = period_name)
#     
#     # Append results to the combined list
#     pam_combined_results[[paste(hdss, period_name, sep = "_")]] <- disease_clusters
#   }
# }
# 
# # Combine all HDSS results into one data frame
# final_pam_results <- bind_rows(pam_combined_results)
# 
# # Save the results to a CSV file in the 'PAM' folder
# output_file_path <- file.path(output_directory, "PAM_Clusters_By_Time_Period.csv")
# write.csv(final_pam_results, file = output_file_path, row.names = FALSE)
# 
# # Print confirmation message
# cat("PAM clustering results over time saved to:", output_file_path)
# 
# # ============================================================
# PAM clustering (Period-split)  --- PER HDSS
# Majority-rule choose k in {2,3,4,5,6}
# Pre-Covid LEFT | Covid RIGHT (combined plots per HDSS)
# Same plot/layout as your LCA workflow
# ============================================================

library(data.table)
library(dplyr)
library(cluster)      # pam(), daisy()
library(fpc)          # cluster.stats()
library(nnet)
library(broom)
library(ggplot2)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")

# IMPORTANT: set to your HDSS column name in master_dataset
hdss_col <- "hdss_name"

req_cols <- unique(c(disease_cols, covariates, hdss_col))

# -----------------------------
# Helpers (same as before)
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  if (startsWith(term, "period")) {
    lvl <- sub("^period", "", term)
    return(paste0("Period: ", lvl, " vs Pre-COVID"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# ============================================================
# PAM majority-rule runner (k=2..6)
# - Uses Gower/Jaccard-like distance for binary diseases via daisy(..., type=asymm)
# - Majority-rule uses 4 criteria:
#     1) Silhouette (max)
#     2) Calinski-Harabasz (max)
#     3) Dunn (max)
#     4) Within-cluster sum of distances (min)  [fpc::cluster.stats$within.cluster.ss]
# ============================================================
run_pam_majority <- function(dt, output_prefix,
                             sig_thr = 0.40, min_k = 2,
                             k_range = 2:6) {
  
  # --- clean disease matrix to 0/1 numeric ---
  X <- as.data.frame(dt[, ..disease_cols])
  X <- X %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, as.numeric(.))))
  
  if (nrow(X) < 50) stop("Insufficient rows for PAM (need >= 50).")
  
  # --- dissimilarity: treat diseases as asymmetric binary (presence more informative) ---
  diss <- daisy(X, metric = "gower", type = list(asymm = colnames(X)))
  
  # --- fit PAM for each k, compute indices ---
  stats_list <- lapply(k_range, function(k) {
    pam_fit <- tryCatch(
      pam(diss, k = k, diss = TRUE),
      error = function(e) NULL
    )
    if (is.null(pam_fit)) return(NULL)
    
    cs <- cluster.stats(d = diss, clustering = pam_fit$clustering, silhouette = TRUE)
    
    # fpc::cluster.stats returns:
    # - avg.silwidth
    # - ch (Calinski-Harabasz)
    # - dunn
    # - within.cluster.ss  (lower better)
    data.table(
      k = k,
      model = list(pam_fit),
      sil = cs$avg.silwidth,
      ch  = cs$ch,
      dunn = cs$dunn,
      wcss = cs$within.cluster.ss
    )
  })
  
  stats <- rbindlist(stats_list, fill = TRUE)
  stats <- stats[!is.na(k)]
  if (nrow(stats) == 0) stop("No PAM models converged for k=2..6.")
  
  # --- majority rule winners ---
  best_sil  <- stats[which.max(sil),  k]
  best_ch   <- stats[which.max(ch),   k]
  best_dunn <- stats[which.max(dunn), k]
  best_wcss <- stats[which.min(wcss), k]
  
  stats[, wins := 0L]
  stats[k == best_sil,  wins := wins + 1L]
  stats[k == best_ch,   wins := wins + 1L]
  stats[k == best_dunn, wins := wins + 1L]
  stats[k == best_wcss, wins := wins + 1L]
  
  # pick k with most wins; break ties by silhouette then CH
  best_k <- stats[order(-wins, -sil, -ch)][1, k]
  best_model <- stats[k == best_k, model][[1]]
  
  # save model selection table
  fwrite(stats[, .(k, sil, ch, dunn, wcss, wins)],
         file.path(output_directory, paste0(output_prefix, "_PAM_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, stats[k == best_k, wins]))
  
  # --- cluster probabilities (prevalence) and signatures ---
  X_dt <- as.data.table(X)
  cl <- best_model$clustering  # 1..k
  X_dt[, Cluster := as.integer(cl)]
  
  cluster_probs <- melt(
    X_dt,
    id.vars = "Cluster",
    measure.vars = disease_cols,
    variable.name = "Disease",
    value.name = "Value"
  )[, .(Probability = mean(Value, na.rm = TRUE)), by = .(Cluster, Disease)]
  setorder(cluster_probs, Cluster, -Probability)
  
  choose_diseases_one_cluster <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_cluster <- cluster_probs[, .(
    Diseases = choose_diseases_one_cluster(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Cluster]
  setorder(diseases_by_cluster, Cluster)
  
  fwrite(diseases_by_cluster,
         file.path(output_directory, paste0(output_prefix, "_PAM_Disease_Clusters.csv")))
  
  # cluster proportions
  props <- as.data.table(table(Cluster = cl))
  setnames(props, "N", "Count")
  props[, Cluster := as.integer(Cluster)]
  props[, ClusterPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_cluster, by = "Cluster", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  setorder(props, Cluster)
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = as.integer(cl),
    props = props,
    diseases_by_cluster = diseases_by_cluster,
    cluster_probs = cluster_probs,
    selection = stats
  )
}

# ============================================================
# Plots (same style/layout)
# ============================================================
plot_membership_one_period_pam <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClusterLabel = paste0("Cluster ", Cluster, " (", sprintf("%.2f", ClusterPercent), "%)")
    )
  
  lines <- paste0(
    "Cluster ", plot_df$Cluster, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClusterPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClusterLabel), y = ClusterPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClusterPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Cluster membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClusterPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

run_multinom_pam_within_period <- function(dt, cluster_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, PAM_Cluster := as.integer(cluster_assignments)]
  dat <- dat[!is.na(PAM_Cluster)]
  
  # baseline = smallest cluster
  smallest_cluster <- props[which.min(ClusterPercent), Cluster]
  dat[, PAM_Cluster := factor(PAM_Cluster)]
  dat[, PAM_Cluster := relevel(PAM_Cluster, ref = as.character(smallest_cluster))]
  
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("PAM_Cluster ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Cluster"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Cluster_label <- paste0(
    "Cluster ", props_df$Cluster, " (", sprintf("%.2f", props_df$ClusterPercent), "%):\n",
    props_df$Diseases
  )
  cl_map <- setNames(props_df$Cluster_label, props_df$Cluster)
  
  td$Cluster <- factor(td$Cluster, levels = sort(unique(td$Cluster)))
  td$Cluster_label <- paste0("Cluster ", td$Cluster, ":\n", cl_map[as.character(td$Cluster)])
  
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Cluster_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# MAIN CODE - PER HDSS, combined period plots (Pre LEFT | Covid RIGHT)
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) {
  stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))
}

dt_all <- as.data.table(master_dataset)[, ..req_cols]

if (!hdss_col %in% names(dt_all)) stop("HDSS column not found: ", hdss_col)
hdss_to_run <- sort(unique(as.character(dt_all[[hdss_col]])))

all_combined_membership_plots <- list()
all_combined_forest_plots <- list()

for (h in hdss_to_run) {
  
  dt_h <- dt_all[get(hdss_col) == h]
  
  if (nrow(dt_h) < 50) {
    message("Skipping HDSS: ", h, " (n < 50).")
    next
  }
  
  safe_hdss <- gsub("[^A-Za-z0-9]+", "", h)
  base_prefix <- paste0("PAM_HDSS_", safe_hdss, "_PeriodSplit")
  
  # ---- PRE-COVID (LEFT) ----
  dt_pre <- dt_h[period == "Pre_Covid"]
  pam_pre <- NULL; mem_pre <- NULL; mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    pam_pre <- run_pam_majority(
      dt_pre,
      output_prefix = paste0("PAM_HDSS_", safe_hdss, "_Pre_Covid"),
      sig_thr = 0.40, min_k = 2,
      k_range = 2:6
    )
    
    mem_pre <- plot_membership_one_period_pam(
      pam_pre$props,
      title_text = paste0(h, " — Pre-Covid (PAM)")
    )
    
    mn_pre <- run_multinom_pam_within_period(
      dt_pre, pam_pre$assignments, pam_pre$props,
      title_text = paste0("Multinomial ORs — ", h, " (Pre-Covid, PAM)"),
      max_or = 50
    )
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0("PAM_HDSS_", safe_hdss, "_Pre_Covid_Multinom_ORs.csv")))
    }
    
  } else {
    message("Skipping Pre-Covid for HDSS ", h, " (n < 50).")
  }
  
  # ---- COVID (RIGHT) ----
  dt_cov <- dt_h[period == "Covid"]
  pam_cov <- NULL; mem_cov <- NULL; mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    pam_cov <- run_pam_majority(
      dt_cov,
      output_prefix = paste0("PAM_HDSS_", safe_hdss, "_Covid"),
      sig_thr = 0.40, min_k = 2,
      k_range = 2:6
    )
    
    mem_cov <- plot_membership_one_period_pam(
      pam_cov$props,
      title_text = paste0(h, " — Covid (PAM)")
    )
    
    mn_cov <- run_multinom_pam_within_period(
      dt_cov, pam_cov$assignments, pam_cov$props,
      title_text = paste0("Multinomial ORs — ", h, " (Covid, PAM)"),
      max_or = 50
    )
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0("PAM_HDSS_", safe_hdss, "_Covid_Multinom_ORs.csv")))
    }
    
  } else {
    message("Skipping Covid for HDSS ", h, " (n < 50).")
  }
  
  # ---- PLACEHOLDERS (if needed) ----
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() +
      theme_void() +
      ggtitle(paste0(h, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() +
      theme_void() +
      ggtitle(paste0(h, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # ---- COMBINED MEMBERSHIP PLOT (Pre LEFT | Covid RIGHT) ----
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("PAM Cluster Membership — ", h, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(
    file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
    mem_combo, width = 20, height = 7, dpi = 600, bg = "white"
  )
  
  all_combined_membership_plots[[h]] <- mem_combo
  
  # ---- COMBINED FOREST PLOT (if available) ----
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by PAM Cluster — ", h, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(
      file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
      forest_combo, width = 26, height = 10, dpi = 600, bg = "white"
    )
    
    all_combined_forest_plots[[h]] <- forest_combo
    
  } else if (!is.null(mn_pre)) {
    all_combined_forest_plots[[h]] <- mn_pre$forest
  } else if (!is.null(mn_cov)) {
    all_combined_forest_plots[[h]] <- mn_cov$forest
  }
  
  message("Processed HDSS (PAM): ", h)
}

# ============================================================
# PRINT ALL COMBINED PLOTS (optional)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING ALL COMBINED PAM PLOTS (PER HDSS)\n")
cat(strrep("=", 80), "\n\n")

cat(paste0("\n", strrep("-", 80), "\n"))
cat("COMBINED MEMBERSHIP PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("-", 80), "\n\n")

for (h in names(all_combined_membership_plots)) {
  cat("\nHDSS:", h, "\n")
  print(all_combined_membership_plots[[h]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("COMBINED FOREST PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("=", 80), "\n\n")

for (h in names(all_combined_forest_plots)) {
  cat("\nHDSS:", h, "\n")
  print(all_combined_forest_plots[[h]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)




#############################################################
#By Region



# ============================================================
# PAM clustering (Period-split)  --- PER REGION
# Majority-rule choose k in {2,3,4,5,6}
# Pre-Covid LEFT | Covid RIGHT (combined plots per REGION)
# Same plot/layout as your LCA workflow
# ============================================================

library(data.table)
library(dplyr)
library(cluster)      # pam(), daisy()
library(fpc)          # cluster.stats()
library(nnet)
library(broom)
library(ggplot2)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")
req_cols <- unique(c(disease_cols, covariates))

# -----------------------------
# Helpers (same as before)
# -----------------------------
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  # period is constant inside period-subset so won't appear
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# ============================================================
# PAM majority-rule runner (k=2..6)
# - Binary diseases -> asymmetric Gower (presence matters)
# - Majority-rule over: silhouette (max), CH (max), Dunn (max), WCSS (min)
# ============================================================
run_pam_majority <- function(dt, output_prefix,
                             sig_thr = 0.40, min_k = 2,
                             k_range = 2:6) {
  
  X <- as.data.frame(dt[, ..disease_cols])
  X <- X %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, as.numeric(.))))
  
  if (nrow(X) < 50) stop("Insufficient rows for PAM (need >= 50).")
  
  diss <- daisy(X, metric = "gower", type = list(asymm = colnames(X)))
  
  stats_list <- lapply(k_range, function(k) {
    pam_fit <- tryCatch(pam(diss, k = k, diss = TRUE), error = function(e) NULL)
    if (is.null(pam_fit)) return(NULL)
    
    cs <- cluster.stats(d = diss, clustering = pam_fit$clustering, silhouette = TRUE)
    
    data.table(
      k = k,
      model = list(pam_fit),
      sil = cs$avg.silwidth,
      ch  = cs$ch,
      dunn = cs$dunn,
      wcss = cs$within.cluster.ss
    )
  })
  
  stats <- rbindlist(stats_list, fill = TRUE)
  stats <- stats[!is.na(k)]
  if (nrow(stats) == 0) stop("No PAM models converged for k=2..6.")
  
  best_sil  <- stats[which.max(sil),  k]
  best_ch   <- stats[which.max(ch),   k]
  best_dunn <- stats[which.max(dunn), k]
  best_wcss <- stats[which.min(wcss), k]
  
  stats[, wins := 0L]
  stats[k == best_sil,  wins := wins + 1L]
  stats[k == best_ch,   wins := wins + 1L]
  stats[k == best_dunn, wins := wins + 1L]
  stats[k == best_wcss, wins := wins + 1L]
  
  best_k <- stats[order(-wins, -sil, -ch)][1, k]
  best_model <- stats[k == best_k, model][[1]]
  
  fwrite(stats[, .(k, sil, ch, dunn, wcss, wins)],
         file.path(output_directory, paste0(output_prefix, "_PAM_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, stats[k == best_k, wins]))
  
  X_dt <- as.data.table(X)
  cl <- best_model$clustering
  X_dt[, Cluster := as.integer(cl)]
  
  cluster_probs <- melt(
    X_dt,
    id.vars = "Cluster",
    measure.vars = disease_cols,
    variable.name = "Disease",
    value.name = "Value"
  )[, .(Probability = mean(Value, na.rm = TRUE)), by = .(Cluster, Disease)]
  setorder(cluster_probs, Cluster, -Probability)
  
  choose_diseases_one_cluster <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_cluster <- cluster_probs[, .(
    Diseases = choose_diseases_one_cluster(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Cluster]
  setorder(diseases_by_cluster, Cluster)
  
  fwrite(diseases_by_cluster,
         file.path(output_directory, paste0(output_prefix, "_PAM_Disease_Clusters.csv")))
  
  props <- as.data.table(table(Cluster = cl))
  setnames(props, "N", "Count")
  props[, Cluster := as.integer(Cluster)]
  props[, ClusterPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_cluster, by = "Cluster", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  setorder(props, Cluster)
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = as.integer(cl),
    props = props,
    diseases_by_cluster = diseases_by_cluster,
    cluster_probs = cluster_probs,
    selection = stats
  )
}

# ============================================================
# Plots (same layout)
# ============================================================
plot_membership_one_period_pam <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClusterLabel = paste0("Cluster ", Cluster, " (", sprintf("%.2f", ClusterPercent), "%)")
    )
  
  lines <- paste0(
    "Cluster ", plot_df$Cluster, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClusterPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClusterLabel), y = ClusterPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClusterPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Cluster membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClusterPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

run_multinom_pam_within_period <- function(dt, cluster_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, PAM_Cluster := as.integer(cluster_assignments)]
  dat <- dat[!is.na(PAM_Cluster)]
  
  # baseline = smallest cluster
  smallest_cluster <- props[which.min(ClusterPercent), Cluster]
  dat[, PAM_Cluster := factor(PAM_Cluster)]
  dat[, PAM_Cluster := relevel(PAM_Cluster, ref = as.character(smallest_cluster))]
  
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("PAM_Cluster ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Cluster"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Cluster_label <- paste0(
    "Cluster ", props_df$Cluster, " (", sprintf("%.2f", props_df$ClusterPercent), "%):\n",
    props_df$Diseases
  )
  cl_map <- setNames(props_df$Cluster_label, props_df$Cluster)
  
  td$Cluster <- factor(td$Cluster, levels = sort(unique(td$Cluster)))
  td$Cluster_label <- paste0("Cluster ", td$Cluster, ":\n", cl_map[as.character(td$Cluster)])
  
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Cluster_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# MAIN CODE - PER REGION, combined period plots (Pre LEFT | Covid RIGHT)
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) {
  stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))
}

dt_all <- as.data.table(master_dataset)[, ..req_cols]

regions_to_run <- c("Southern Africa", "East Africa", "West Africa", "South Asia")

all_combined_membership_plots <- list()
all_combined_forest_plots <- list()

for (r in regions_to_run) {
  
  dt_r <- dt_all[region == r]
  
  if (nrow(dt_r) < 50) {
    message("Skipping region: ", r, " (n < 50).")
    next
  }
  
  safe_region <- gsub("\\s+", "", r)
  base_prefix <- paste0("PAM_Region_", safe_region, "_PeriodSplit")
  
  # ---- PRE-COVID (LEFT) ----
  dt_pre <- dt_r[period == "Pre_Covid"]
  pam_pre <- NULL; mem_pre <- NULL; mn_pre <- NULL
  
  if (nrow(dt_pre) >= 50) {
    pam_pre <- run_pam_majority(
      dt_pre,
      output_prefix = paste0("PAM_Region_", safe_region, "_Pre_Covid"),
      sig_thr = 0.40, min_k = 2,
      k_range = 2:6
    )
    
    mem_pre <- plot_membership_one_period_pam(
      pam_pre$props,
      title_text = paste0(r, " — Pre-Covid (PAM)")
    )
    
    mn_pre <- run_multinom_pam_within_period(
      dt_pre, pam_pre$assignments, pam_pre$props,
      title_text = paste0("Multinomial ORs — ", r, " (Pre-Covid, PAM)"),
      max_or = 50
    )
    
    if (!is.null(mn_pre)) {
      fwrite(as.data.table(mn_pre$td),
             file.path(output_directory, paste0("PAM_Region_", safe_region, "_Pre_Covid_Multinom_ORs.csv")))
    }
    
  } else {
    message("Skipping Pre-Covid for region ", r, " (n < 50).")
  }
  
  # ---- COVID (RIGHT) ----
  dt_cov <- dt_r[period == "Covid"]
  pam_cov <- NULL; mem_cov <- NULL; mn_cov <- NULL
  
  if (nrow(dt_cov) >= 50) {
    pam_cov <- run_pam_majority(
      dt_cov,
      output_prefix = paste0("PAM_Region_", safe_region, "_Covid"),
      sig_thr = 0.40, min_k = 2,
      k_range = 2:6
    )
    
    mem_cov <- plot_membership_one_period_pam(
      pam_cov$props,
      title_text = paste0(r, " — Covid (PAM)")
    )
    
    mn_cov <- run_multinom_pam_within_period(
      dt_cov, pam_cov$assignments, pam_cov$props,
      title_text = paste0("Multinomial ORs — ", r, " (Covid, PAM)"),
      max_or = 50
    )
    
    if (!is.null(mn_cov)) {
      fwrite(as.data.table(mn_cov$td),
             file.path(output_directory, paste0("PAM_Region_", safe_region, "_Covid_Multinom_ORs.csv")))
    }
    
  } else {
    message("Skipping Covid for region ", r, " (n < 50).")
  }
  
  # ---- PLACEHOLDERS (if needed) ----
  if (is.null(mem_pre)) {
    mem_pre <- ggplot() +
      theme_void() +
      ggtitle(paste0(r, " — Pre-Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  if (is.null(mem_cov)) {
    mem_cov <- ggplot() +
      theme_void() +
      ggtitle(paste0(r, " — Covid (skipped)")) +
      theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
  }
  
  # ---- COMBINED MEMBERSHIP PLOT (Pre LEFT | Covid RIGHT) ----
  mem_combo <- mem_pre + mem_cov +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("PAM Cluster Membership — ", r, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(
    file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
    mem_combo, width = 20, height = 7, dpi = 600, bg = "white"
  )
  
  all_combined_membership_plots[[r]] <- mem_combo
  
  # ---- COMBINED FOREST PLOT (if available) ----
  if (!is.null(mn_pre) && !is.null(mn_cov)) {
    forest_combo <- mn_pre$forest + mn_cov$forest +
      plot_layout(ncol = 2, widths = c(1, 1)) +
      plot_annotation(
        title = paste0("Multinomial ORs by PAM Cluster — ", r, " (Pre-Covid vs Covid)"),
        theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
      )
    
    ggsave(
      file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
      forest_combo, width = 26, height = 10, dpi = 600, bg = "white"
    )
    
    all_combined_forest_plots[[r]] <- forest_combo
    
  } else if (!is.null(mn_pre)) {
    all_combined_forest_plots[[r]] <- mn_pre$forest
  } else if (!is.null(mn_cov)) {
    all_combined_forest_plots[[r]] <- mn_cov$forest
  }
  
  message("Processed region (PAM): ", r)
}

# ============================================================
# PRINT ALL COMBINED PLOTS (optional)
# ============================================================
cat(paste0("\n", strrep("=", 80), "\n"))
cat("PRINTING ALL COMBINED PAM PLOTS (PER REGION)\n")
cat(strrep("=", 80), "\n\n")

cat(paste0("\n", strrep("-", 80), "\n"))
cat("COMBINED MEMBERSHIP PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("-", 80), "\n\n")

for (r in names(all_combined_membership_plots)) {
  cat("\nRegion:", r, "\n")
  print(all_combined_membership_plots[[r]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

cat(paste0("\n", strrep("=", 80), "\n"))
cat("COMBINED FOREST PLOTS (Pre-Covid LEFT | Covid RIGHT)\n")
cat(strrep("=", 80), "\n\n")

for (r in names(all_combined_forest_plots)) {
  cat("\nRegion:", r, "\n")
  print(all_combined_forest_plots[[r]])
  cat(paste0("\n", strrep("-", 40), "\n"))
}

message("\nALL DONE ✅ Outputs saved in: ", output_directory)



######################################################
#Overal split
#######################################################


# ============================================================
# PAM clustering (Period-split)  --- OVERALL (pooled)
# Majority-rule choose k in {2,3,4,5,6}
# Pre-Covid LEFT | Covid RIGHT (combined plots overall)
# Same plot/layout as your REGION PAM workflow
# ============================================================

library(data.table)
library(dplyr)
library(cluster)      # pam(), daisy()
library(fpc)          # cluster.stats()
library(nnet)
library(broom)
library(ggplot2)
library(stringr)
library(forcats)
library(patchwork)

set.seed(20240215)

# -----------------------------
# Output directory
# -----------------------------
output_directory <- "C:/Users/cyrch/OneDrive - University of Witwatersrand/New_VA/Results/LCA_Full_and_Regions"
if (!dir.exists(output_directory)) dir.create(output_directory, recursive = TRUE)

# -----------------------------
# Required columns
# -----------------------------
disease_cols <- c("TB","HIV","HPT","HD","DM","Asthma","Epilepsy",
                  "Cancer","COPD","Dimentia","KD","LD","Stroke")

covariates <- c("Alcohol", "age_group", "Tobacco", "sex", "region", "marriage_status", "period")
req_cols <- unique(c(disease_cols, covariates))

# ============================================================
# Helpers (same as before)
# ============================================================
prep_covariates <- function(dt) {
  dt <- copy(dt)
  
  # sex
  dt[, sex := fifelse(sex %in% c(1, "1", "M", "Male", "male"), "Male",
                      fifelse(sex %in% c(0, "0", "F", "Female", "female"), "Female", NA_character_))]
  dt[, sex := factor(sex, levels = c("Female", "Male"))]
  
  # Alcohol
  dt[, Alcohol := fifelse(Alcohol %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Alcohol %in% c(0, "0", "No", "NO", "N"), "No", as.character(Alcohol)))]
  dt[, Alcohol := factor(Alcohol)]
  if (all(c("No","Yes") %in% levels(dt$Alcohol))) dt[, Alcohol := relevel(Alcohol, "No")]
  
  # Tobacco
  dt[, Tobacco := fifelse(Tobacco %in% c(1, "1", "Yes", "YES", "Y"), "Yes",
                          fifelse(Tobacco %in% c(0, "0", "No", "NO", "N"), "No", as.character(Tobacco)))]
  dt[, Tobacco := factor(Tobacco)]
  if (all(c("No","Yes") %in% levels(dt$Tobacco))) dt[, Tobacco := relevel(Tobacco, "No")]
  
  # marriage_status
  dt[, marriage_status := as.character(marriage_status)]
  dt[, marriage_status := factor(marriage_status)]
  if ("Married" %in% levels(dt$marriage_status)) dt[, marriage_status := relevel(marriage_status, "Married")]
  
  # period
  dt[, period := as.character(period)]
  dt[, period := factor(period)]
  if ("Pre_Covid" %in% levels(dt$period)) dt[, period := relevel(period, "Pre_Covid")]
  
  # region
  dt[, region := as.character(region)]
  dt[, region := factor(region)]
  if ("Southern Africa" %in% levels(dt$region)) dt[, region := relevel(region, "Southern Africa")]
  
  # age_group
  dt[, age_group := as.character(age_group)]
  dt[, age_group := factor(age_group)]
  
  dt
}

clean_term_label <- function(term) {
  term <- gsub("`", "", term)
  
  if (term == "sexMale") return("Sex: Male vs Female")
  
  if (startsWith(term, "age_group")) {
    lvl <- sub("^age_group", "", term)
    return(paste0("Age group: ", lvl, " vs 0-14"))
  }
  
  if (term == "AlcoholYes") return("Alcohol: Yes vs No")
  if (term == "TobaccoYes") return("Tobacco: Yes vs No")
  
  if (startsWith(term, "marriage_status")) {
    lvl <- sub("^marriage_status", "", term)
    return(paste0("Marital status: ", lvl, " vs Married"))
  }
  
  if (startsWith(term, "region")) {
    lvl <- sub("^region", "", term)
    return(paste0("Region: ", lvl, " vs Southern Africa"))
  }
  
  term
}

cap_extreme_ors <- function(td, max_or = 50) {
  td$estimate_original  <- td$estimate
  td$conf.low_original  <- td$conf.low
  td$conf.high_original <- td$conf.high
  
  td$estimate  <- pmin(td$estimate,  max_or)
  td$conf.high <- pmin(td$conf.high, max_or)
  
  td$capped <- td$estimate_original > max_or | td$conf.high_original > max_or
  td
}

wrap_diseases_3_per_line <- function(x) {
  if (is.na(x) || x == "") return("")
  d <- str_split(x, "\\s*,\\s*")[[1]]
  d <- str_trim(d)
  d <- d[d != ""]
  if (length(d) == 0) return("")
  chunks <- split(d, ceiling(seq_along(d) / 3))
  paste(vapply(chunks, paste, collapse = ", ", FUN.VALUE = character(1)), collapse = "\n")
}

build_dynamic_terms <- function(dat, candidate_terms) {
  keep <- c()
  for (v in candidate_terms) {
    if (!v %in% names(dat)) next
    if (!is.factor(dat[[v]])) dat[[v]] <- as.factor(dat[[v]])
    if (nlevels(dat[[v]]) >= 2) keep <- c(keep, v)
  }
  keep
}

# ============================================================
# PAM majority-rule runner (k=2..6)
# - Binary diseases -> asymmetric Gower (presence matters)
# - Majority-rule over: silhouette (max), CH (max), Dunn (max), WCSS (min)
# ============================================================
run_pam_majority <- function(dt, output_prefix,
                             sig_thr = 0.40, min_k = 2,
                             k_range = 2:6) {
  
  X <- as.data.frame(dt[, ..disease_cols])
  X <- X %>%
    mutate(across(everything(), ~ ifelse(is.na(.) | !( . %in% c(0,1)), 0, as.numeric(.))))
  
  if (nrow(X) < 50) stop("Insufficient rows for PAM (need >= 50).")
  
  diss <- daisy(X, metric = "gower", type = list(asymm = colnames(X)))
  
  stats_list <- lapply(k_range, function(k) {
    pam_fit <- tryCatch(pam(diss, k = k, diss = TRUE), error = function(e) NULL)
    if (is.null(pam_fit)) return(NULL)
    
    cs <- cluster.stats(d = diss, clustering = pam_fit$clustering, silhouette = TRUE)
    
    data.table(
      k = k,
      model = list(pam_fit),
      sil = cs$avg.silwidth,
      ch  = cs$ch,
      dunn = cs$dunn,
      wcss = cs$within.cluster.ss
    )
  })
  
  stats <- rbindlist(stats_list, fill = TRUE)
  stats <- stats[!is.na(k)]
  if (nrow(stats) == 0) stop("No PAM models converged for k=2..6.")
  
  best_sil  <- stats[which.max(sil),  k]
  best_ch   <- stats[which.max(ch),   k]
  best_dunn <- stats[which.max(dunn), k]
  best_wcss <- stats[which.min(wcss), k]
  
  stats[, wins := 0L]
  stats[k == best_sil,  wins := wins + 1L]
  stats[k == best_ch,   wins := wins + 1L]
  stats[k == best_dunn, wins := wins + 1L]
  stats[k == best_wcss, wins := wins + 1L]
  
  best_k <- stats[order(-wins, -sil, -ch)][1, k]
  best_model <- stats[k == best_k, model][[1]]
  
  fwrite(stats[, .(k, sil, ch, dunn, wcss, wins)],
         file.path(output_directory, paste0(output_prefix, "_PAM_ModelSelection.csv")))
  
  message(sprintf("[%s] Selected k=%d (wins=%d).", output_prefix, best_k, stats[k == best_k, wins]))
  
  X_dt <- as.data.table(X)
  cl <- best_model$clustering
  X_dt[, Cluster := as.integer(cl)]
  
  cluster_probs <- melt(
    X_dt,
    id.vars = "Cluster",
    measure.vars = disease_cols,
    variable.name = "Disease",
    value.name = "Value"
  )[, .(Probability = mean(Value, na.rm = TRUE)), by = .(Cluster, Disease)]
  setorder(cluster_probs, Cluster, -Probability)
  
  choose_diseases_one_cluster <- function(df_one, sig_thr, min_k) {
    df_one <- df_one[order(-Probability)]
    picked <- df_one[Probability >= sig_thr, Disease]
    if (length(picked) < min_k) {
      picked <- unique(c(picked, df_one$Disease[seq_len(min(min_k, nrow(df_one)))]))
    }
    paste(picked, collapse = ", ")
  }
  
  diseases_by_cluster <- cluster_probs[, .(
    Diseases = choose_diseases_one_cluster(.SD, sig_thr = sig_thr, min_k = min_k)
  ), by = Cluster]
  setorder(diseases_by_cluster, Cluster)
  
  fwrite(diseases_by_cluster,
         file.path(output_directory, paste0(output_prefix, "_PAM_Disease_Clusters.csv")))
  
  props <- as.data.table(table(Cluster = cl))
  setnames(props, "N", "Count")
  props[, Cluster := as.integer(Cluster)]
  props[, ClusterPercent := 100 * Count / sum(Count)]
  props <- merge(props, diseases_by_cluster, by = "Cluster", all.x = TRUE)
  props[is.na(Diseases), Diseases := "—"]
  setorder(props, Cluster)
  
  list(
    best_k = best_k,
    best_model = best_model,
    assignments = as.integer(cl),
    props = props,
    diseases_by_cluster = diseases_by_cluster,
    cluster_probs = cluster_probs,
    selection = stats
  )
}

# ============================================================
# Plots (same layout)
# ============================================================
plot_membership_one_period_pam <- function(props, title_text) {
  
  plot_df <- as.data.frame(props) %>%
    mutate(
      Diseases = ifelse(is.na(Diseases) | Diseases == "", "—", Diseases),
      Diseases_wrapped = vapply(Diseases, wrap_diseases_3_per_line, FUN.VALUE = character(1)),
      ClusterLabel = paste0("Cluster ", Cluster, " (", sprintf("%.2f", ClusterPercent), "%)")
    )
  
  lines <- paste0(
    "Cluster ", plot_df$Cluster, ": ",
    plot_df$Diseases_wrapped,
    " (", sprintf("%.2f", plot_df$ClusterPercent), "%)"
  )
  
  chunks <- split(lines, ceiling(seq_along(lines) / 3))
  strip_text <- paste(vapply(chunks, paste, collapse = "   |   ", FUN.VALUE = character(1)),
                      collapse = "\n")
  plot_df$facet <- strip_text
  
  ggplot(plot_df, aes(x = fct_inorder(ClusterLabel), y = ClusterPercent)) +
    geom_col(fill = "grey40", width = 0.7) +
    geom_text(aes(label = sprintf("%.2f%%", ClusterPercent)),
              vjust = -0.35, size = 4.0, fontface = "bold") +
    facet_wrap(~ facet, nrow = 1) +
    labs(title = title_text, x = NULL, y = "Cluster membership (%)") +
    coord_cartesian(ylim = c(0, max(plot_df$ClusterPercent) * 1.25)) +
    theme_bw(base_size = 13) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.background = element_rect(fill = "grey95", colour = "grey20", linewidth = 1),
      strip.text = element_text(size = 10, face = "bold", hjust = 0, lineheight = 1.15),
      strip.placement = "outside",
      axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10, face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 14, r = 10, b = 10, l = 10)
    )
}

run_multinom_pam_within_period <- function(dt, cluster_assignments, props,
                                           title_text, max_or = 50) {
  
  dat <- copy(dt)
  dat <- prep_covariates(dat)
  
  dat[, PAM_Cluster := as.integer(cluster_assignments)]
  dat <- dat[!is.na(PAM_Cluster)]
  
  smallest_cluster <- props[which.min(ClusterPercent), Cluster]
  dat[, PAM_Cluster := factor(PAM_Cluster)]
  dat[, PAM_Cluster := relevel(PAM_Cluster, ref = as.character(smallest_cluster))]
  
  # OVERALL model: allow region to enter if it varies
  candidate_terms <- c("age_group", "sex", "marriage_status", "Alcohol", "Tobacco", "region")
  dyn_terms <- build_dynamic_terms(as.data.frame(dat), candidate_terms)
  
  if (length(dyn_terms) == 0) {
    message("Skipping multinomial: no covariates with >=2 levels in this subset.")
    return(NULL)
  }
  
  form <- as.formula(paste("PAM_Cluster ~", paste(dyn_terms, collapse = " + ")))
  mod <- multinom(form, data = as.data.frame(dat), trace = FALSE)
  
  td <- tidy(mod, exponentiate = TRUE, conf.int = TRUE, conf.level = 0.95)
  names(td)[names(td) == "y.level"] <- "Cluster"
  td <- td[td$term != "(Intercept)", ]
  
  td$term_label <- vapply(td$term, clean_term_label, FUN.VALUE = character(1))
  td$sig <- ifelse(td$conf.low > 1 | td$conf.high < 1, "Significant", "NS")
  td$sig <- factor(td$sig, levels = c("Significant", "NS"))
  td <- cap_extreme_ors(td, max_or = max_or)
  
  props_df <- as.data.frame(props)
  props_df$Cluster_label <- paste0(
    "Cluster ", props_df$Cluster, " (", sprintf("%.2f", props_df$ClusterPercent), "%):\n",
    props_df$Diseases
  )
  cl_map <- setNames(props_df$Cluster_label, props_df$Cluster)
  
  td$Cluster <- factor(td$Cluster, levels = sort(unique(td$Cluster)))
  td$Cluster_label <- paste0("Cluster ", td$Cluster, ":\n", cl_map[as.character(td$Cluster)])
  
  term_levels <- unique(td$term_label)
  term_levels <- term_levels[!is.na(term_levels)]
  block_order <- c("Age group:", "Sex", "Marital status:", "Alcohol:", "Tobacco:", "Region:")
  ordered <- unlist(lapply(block_order, function(b) grep(paste0("^", b), term_levels, value = TRUE)))
  ordered <- c(ordered, setdiff(term_levels, ordered))
  td$term_label <- factor(td$term_label, levels = rev(ordered))
  
  p <- ggplot(td, aes(x = estimate, y = term_label, xmin = conf.low, xmax = conf.high, shape = sig)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey30", linewidth = 1) +
    geom_point(size = 3.2, stroke = 1) +
    geom_errorbar(height = 0.22, linewidth = 1.1) +
    scale_x_log10(
      breaks = c(0.1, 0.5, 1, 2, 5, 10, 20, 50),
      limits = c(0.05, max_or * 1.05),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    scale_shape_manual(values = c("Significant" = 16, "NS" = 1),
                       guide = guide_legend(title = NULL)) +
    labs(title = title_text, x = "Odds Ratio (95% CI)", y = NULL) +
    facet_wrap(~ Cluster_label, nrow = 4, ncol = 2, scales = "free_y") +
    theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      strip.text = element_text(size = 10, face = "bold"),
      axis.text.y = element_text(size = 9, face = "bold"),
      axis.text.x = element_text(size = 10, angle = 45, hjust = 1),
      panel.grid.major.x = element_line(color = "gray80", linewidth = 0.6),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      strip.background = element_rect(fill = "gray90", color = "gray20", linewidth = 1.0),
      panel.border = element_rect(color = "gray20", linewidth = 1.1),
      plot.margin = margin(5, 10, 5, 8)
    )
  
  if (any(td$capped, na.rm = TRUE)) {
    capped_df <- td[td$capped %in% TRUE, ]
    p <- p + geom_text(
      data = capped_df,
      aes(x = max_or * 0.96, y = term_label, label = paste0(">", max_or)),
      inherit.aes = FALSE,
      size = 4.2,
      color = "gray20",
      hjust = 1,
      vjust = 0.5,
      fontface = "bold"
    )
  }
  
  list(model = mod, td = td, forest = p)
}

# ============================================================
# MAIN CODE - OVERALL, combined period plots (Pre LEFT | Covid RIGHT)
# ============================================================

missing_cols <- setdiff(req_cols, names(master_dataset))
if (length(missing_cols) > 0) {
  stop("Missing columns in master_dataset: ", paste(missing_cols, collapse = ", "))
}

dt_all <- as.data.table(master_dataset)[, ..req_cols]

# pooled dataset label/prefix
overall_label  <- "Overall"
base_prefix    <- "PAM_Overall_PeriodSplit"

# ---- PRE-COVID (LEFT) ----
dt_pre <- dt_all[period == "Pre_Covid"]
pam_pre <- NULL; mem_pre <- NULL; mn_pre <- NULL

if (nrow(dt_pre) >= 50) {
  
  pam_pre <- run_pam_majority(
    dt_pre,
    output_prefix = "PAM_Overall_Pre_Covid",
    sig_thr = 0.40, min_k = 2,
    k_range = 2:6
  )
  
  mem_pre <- plot_membership_one_period_pam(
    pam_pre$props,
    title_text = paste0(overall_label, " — Pre-Covid (PAM)")
  )
  
  mn_pre <- run_multinom_pam_within_period(
    dt_pre, pam_pre$assignments, pam_pre$props,
    title_text = paste0("Multinomial ORs — ", overall_label, " (Pre-Covid, PAM)"),
    max_or = 50
  )
  
  if (!is.null(mn_pre)) {
    fwrite(as.data.table(mn_pre$td),
           file.path(output_directory, "PAM_Overall_Pre_Covid_Multinom_ORs.csv"))
  }
  
} else {
  message("Skipping Pre-Covid overall (n < 50).")
}

# ---- COVID (RIGHT) ----
dt_cov <- dt_all[period == "Covid"]
pam_cov <- NULL; mem_cov <- NULL; mn_cov <- NULL

if (nrow(dt_cov) >= 50) {
  
  pam_cov <- run_pam_majority(
    dt_cov,
    output_prefix = "PAM_Overall_Covid",
    sig_thr = 0.40, min_k = 2,
    k_range = 2:6
  )
  
  mem_cov <- plot_membership_one_period_pam(
    pam_cov$props,
    title_text = paste0(overall_label, " — Covid (PAM)")
  )
  
  mn_cov <- run_multinom_pam_within_period(
    dt_cov, pam_cov$assignments, pam_cov$props,
    title_text = paste0("Multinomial ORs — ", overall_label, " (Covid, PAM)"),
    max_or = 50
  )
  
  if (!is.null(mn_cov)) {
    fwrite(as.data.table(mn_cov$td),
           file.path(output_directory, "PAM_Overall_Covid_Multinom_ORs.csv"))
  }
  
} else {
  message("Skipping Covid overall (n < 50).")
}

# ---- PLACEHOLDERS (if needed) ----
if (is.null(mem_pre)) {
  mem_pre <- ggplot() +
    theme_void() +
    ggtitle(paste0(overall_label, " — Pre-Covid (skipped)")) +
    theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
}
if (is.null(mem_cov)) {
  mem_cov <- ggplot() +
    theme_void() +
    ggtitle(paste0(overall_label, " — Covid (skipped)")) +
    theme(plot.title = element_text(hjust = 0.5, size = 12, color = "gray50"))
}

# ---- COMBINED MEMBERSHIP PLOT (Pre LEFT | Covid RIGHT) ----
mem_combo <- mem_pre + mem_cov +
  plot_layout(ncol = 2, widths = c(1, 1)) +
  plot_annotation(
    title = paste0("PAM Cluster Membership — ", overall_label, " (Pre-Covid vs Covid)"),
    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
  )

ggsave(
  file.path(output_directory, paste0(base_prefix, "_Membership_PreCovidLEFT_CovidRIGHT.png")),
  mem_combo, width = 20, height = 7, dpi = 600, bg = "white"
)

# ---- COMBINED FOREST PLOT (if available) ----
if (!is.null(mn_pre) && !is.null(mn_cov)) {
  
  forest_combo <- mn_pre$forest + mn_cov$forest +
    plot_layout(ncol = 2, widths = c(1, 1)) +
    plot_annotation(
      title = paste0("Multinomial ORs by PAM Cluster — ", overall_label, " (Pre-Covid vs Covid)"),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16))
    )
  
  ggsave(
    file.path(output_directory, paste0(base_prefix, "_Forest_PreCovidLEFT_CovidRIGHT.png")),
    forest_combo, width = 26, height = 10, dpi = 600, bg = "white"
  )
  
} else if (!is.null(mn_pre)) {
  forest_combo <- mn_pre$forest
} else if (!is.null(mn_cov)) {
  forest_combo <- mn_cov$forest
} else {
  forest_combo <- NULL
}

# ---- Optional: print to console ----
cat(paste0("\n", strrep("=", 80), "\n"))
cat("DONE: OVERALL PAM (PERIOD SPLIT)\n")
cat(strrep("=", 80), "\n\n")

print(mem_combo)
if (!is.null(forest_combo)) print(forest_combo)

message("\nALL DONE ✅ Outputs saved in: ", output_directory)





################################################################
########                                        ################
########         LCA FINAL PLOT                 ################
########                                        ################
################################################################

library(tidyverse)

# ------------------------------------------------------------------
# 1. Data extracted from the figure
# ------------------------------------------------------------------
region_lca_data <- tribble(
  ~Region, ~Period, ~Text,
  
  "Overall", "Pre-Covid",
  "Class 1: HIV, TB (15.13%)\nClass 2: Cancer, HPT (8.89%)\nClass 3: HPT, Stroke, HD, DM (14.76%)\nClass 4: DM, KD (24.99%)\nClass 5: Asthma, COPD (7.10%)\nClass 6: HPT, DM (29.12%)",
  
  "Overall", "Covid",
  "Class 1: HPT, HD, Stroke, DM, KD (11.75%)\nClass 2: HPT, Stroke (38.06%)\nClass 3: DM, HPT (8.34%)\nClass 4: HIV, TB (9.87%)\nClass 5: Cancer, HD (31.98%)",
  
  "Southern Africa", "Pre-Covid",
  "Class 1: Cancer, HPT (23.49%)\nClass 2: HPT, DM (48.21%)\nClass 3: HIV, Cancer (10.73%)\nClass 4: TB, HIV (17.58%)",
  
  "Southern Africa", "Covid",
  "Class 1: HPT, DM, KD (0.87%)\nClass 2: HPT, DM (57.16%)\nClass 3: DM, HPT (9.96%)\nClass 4: HIV, TB (12.82%)\nClass 5: TB, Cancer (19.19%)",
  
  "East Africa", "Pre-Covid",
  "Class 1: Cancer, HIV (67.59%)\nClass 2: Epilepsy, HIV (2.35%)\nClass 3: HPT, DM (30.06%)",
  
  "East Africa", "Covid",
  "Class 1: KD, Cancer (69.17%)\nClass 2: HPT, DM (30.83%)",
  
  "West Africa", "Pre-Covid",
  "Class 1: Asthma, TB (39.88%)\nClass 2: HPT, Epilepsy (60.12%)",
  
  "West Africa", "Covid",
  "Class 1: HPT, Stroke (44.89%)\nClass 2: HPT, HD, Asthma, DM, KD, Stroke, LD (8.01%)\nClass 3: Asthma, Cancer (47.10%)",
  
  "South Asia", "Pre-Covid",
  "Class 1: Dimentia, Stroke (4.82%)\nClass 2: Cancer, LD (24.12%)\nClass 3: HPT, HD, Stroke, DM (25.09%)\nClass 4: Asthma, COPD (14.37%)\nClass 5: HPT, Stroke (31.61%)",
  
  "South Asia", "Covid",
  "Class 1: HPT, HD, Stroke, DM, KD (5.04%)\nClass 2: HPT, Stroke (38.04%)\nClass 3: HD, DM, HPT (22.94%)\nClass 4: Cancer, LD (14.30%)\nClass 5: Dimentia, Stroke (4.66%)\nClass 6: Asthma, HPT (15.01%)"
)

# ------------------------------------------------------------------
# 2. Set ordering
# ------------------------------------------------------------------
region_lca_data <- region_lca_data %>%
  mutate(
    Region = factor(
      Region,
      levels = c("Overall", "Southern Africa", "East Africa", "West Africa", "South Asia")
    ),
    Period = factor(
      Period,
      levels = c("Pre-Covid", "Covid")
    )
  )

# ------------------------------------------------------------------
# 3. Plot
# ------------------------------------------------------------------
p <- ggplot(region_lca_data, aes(x = Period, y = Region)) +
  geom_label(
    aes(label = Text),
    fill = "grey95",
    color = "black",
    label.size = 0.8,
    size = 4,
    fontface = "plain",
    family = "serif",
    label.r = unit(0, "lines"),
    label.padding = unit(0.5, "lines"),
    lineheight = 1.1
  ) +
  scale_y_discrete(limits = rev(levels(region_lca_data$Region))) +
  labs(
    title = "Latent Class Analysis: Disease Classes by Region and Period",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(face = "bold", family = "serif", size = 12),
    axis.text.y = element_text(face = "bold", family = "serif", size = 12),
    axis.ticks = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      family = "serif",
      size = 16
    ),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    strip.background = element_blank(),
    strip.text = element_blank()
  )

print(p)

# ------------------------------------------------------------------
# 4. Save
# ------------------------------------------------------------------
ggsave(
  filename = "LCA_Region_Period_Plot.png",
  plot = p,
  width = 16,
  height = 10,
  dpi = 300,
  bg = "white"
)




library(ggplot2)
library(dplyr)
library(tibble)
library(stringr)

# -----------------------------
# 1. DATA PREPARATION
# -----------------------------
plot_data <- tribble(
  ~macro, ~region, ~site, ~period, ~text, ~is_region_row,
  
  # ==========================================
  # LEFT PANEL: Southern & East Africa
  # ==========================================
  "Southern & East Africa", "Southern Africa", "Southern Africa", "Pre-Covid", "Southern Africa", TRUE,
  "Southern & East Africa", "Southern Africa", "Southern Africa", "Covid",     "Southern Africa", TRUE,
  
  "Southern & East Africa", "Southern Africa", "Agincourt (South Africa)", "Pre-Covid",
  "Class 1: HPT, DM (57.99%)\nClass 2: HIV, TB (42.01%)", FALSE,
  "Southern & East Africa", "Southern Africa", "Agincourt (South Africa)", "Covid",
  "Class 1: HPT, DM (65.79%)\nClass 2: HIV, TB (34.21%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "AHRI (South Africa)", "Pre-Covid",
  "Class 1: TB, HIV (21.91%)\nClass 2: HPT, DM (58.41%)\nClass 3: HIV, Cancer (19.68%)", FALSE,
  "Southern & East Africa", "Southern Africa", "AHRI (South Africa)", "Covid",
  "Class 1: Cancer, COPD (2.99%)\nClass 2: DM, Dementia (21.91%)\nClass 3: TB, HIV (10.24%)\nClass 4: HPT, DM (64.85%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "DIMAMO (South Africa)", "Pre-Covid",
  "Class 1: HPT, DM (54.55%)\nClass 2: HIV, TB (45.45%)", FALSE,
  "Southern & East Africa", "Southern Africa", "DIMAMO (South Africa)", "Covid",
  "Class 1: DM, HPT (22.06%)\nClass 2: HIV, Dementia (12.21%)\nClass 3: Cancer, TB (19.06%)\nClass 4: HPT, DM (46.68%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "Karonga (Malawi)", "Pre-Covid",
  "Class 1: HPT, DM (47.00%)\nClass 2: HIV, LD (53.00%)", FALSE,
  "Southern & East Africa", "Southern Africa", "Karonga (Malawi)", "Covid",
  "Class 1: HPT, DM (50.36%)\nClass 2: HIV, TB (49.64%)", FALSE,
  
  "Southern & East Africa", "East Africa", "East Africa", "Pre-Covid", "East Africa", TRUE,
  "Southern & East Africa", "East Africa", "East Africa", "Covid",     "East Africa", TRUE,
  
  "Southern & East Africa", "East Africa", "Siaya (Kenya)", "Pre-Covid",
  "Class 1: HPT, DM (48.19%)\nClass 2: Cancer, Epilepsy (22.54%)\nClass 3: HIV, Cancer (13.55%)\nClass 4: TB, HIV (15.72%)", FALSE,
  "Southern & East Africa", "East Africa", "Siaya (Kenya)", "Covid",
  "Class 1: Cancer, HIV (39.56%)\nClass 2: KD, HPT (18.91%)\nClass 3: HPT, DM (41.52%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Harar (Ethiopia)", "Pre-Covid",
  "Class 1: HPT, DM (38.16%)\nClass 2: HD, KD (61.84%)", FALSE,
  "Southern & East Africa", "East Africa", "Harar (Ethiopia)", "Covid",
  "Class 1: LD, Cancer (26.36%)\nClass 2: HPT, DM (73.64%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Haramaya (Ethiopia)", "Pre-Covid",
  "Class 1: LD, KD (34.91%)\nClass 2: KD, HD (65.09%)", FALSE,
  "Southern & East Africa", "East Africa", "Haramaya (Ethiopia)", "Covid",
  "Class 1: HD, KD (22.32%)\nClass 2: KD, LD (77.68%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Kersa (Ethiopia)", "Pre-Covid",
  "Class 1: HD, Cancer (49.85%)\nClass 2: LD, HD (20.35%)\nClass 3: KD, HD (29.79%)", FALSE,
  "Southern & East Africa", "East Africa", "Kersa (Ethiopia)", "Covid",
  "Class 1: KD, HD (22.96%)\nClass 2: HD, KD (22.33%)\nClass 3: Cancer, TB (28.30%)\nClass 4: LD, KD (26.42%)", FALSE,
  
  # ==========================================
  # RIGHT PANEL: West Africa & South Asia
  # ==========================================
  "West Africa & South Asia", "West Africa", "West Africa", "Pre-Covid", "West Africa", TRUE,
  "West Africa & South Asia", "West Africa", "West Africa", "Covid",     "West Africa", TRUE,
  
  "West Africa & South Asia", "West Africa", "Nanoro (Burkina Faso)", "Pre-Covid",
  "Class 1: HPT, Epilepsy (76.69%)\nClass 2: Asthma, TB (23.31%)", FALSE,
  "West Africa & South Asia", "West Africa", "Nanoro (Burkina Faso)", "Covid",
  "Class 1: HPT, HD (40.83%)\nClass 2: Asthma, TB (8.88%)\nClass 3: HD, TB (50.30%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "South Asia", "Pre-Covid", "South Asia", TRUE,
  "West Africa & South Asia", "South Asia", "South Asia", "Covid",     "South Asia", TRUE,
  
  "West Africa & South Asia", "South Asia", "Dhaka (Bangladesh)", "Pre-Covid",
  "No data for the period", FALSE,
  "West Africa & South Asia", "South Asia", "Dhaka (Bangladesh)", "Covid",
  "Class 1: HPT, Stroke, DM, HD (58.20%)\nClass 2: Asthma, Cancer (41.80%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "Chakaria (Bangladesh)", "Pre-Covid",
  "No data for the period", FALSE,
  "West Africa & South Asia", "South Asia", "Chakaria (Bangladesh)", "Covid",
  "Class 1: HPT, HD, Stroke (45.97%)\nClass 2: Cancer, Asthma (54.03%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "Matlab (Bangladesh)", "Pre-Covid",
  "Class 1: HPT, Stroke (37.47%)\nClass 2: Cancer, LD (16.55%)\nClass 3: HD, DM, HPT (19.22%)\nClass 4: Dementia, Stroke (5.06%)\nClass 5: Asthma, COPD (14.89%)\nClass 6: HPT, HD, Asthma, Stroke, DM (6.80%)", FALSE,
  "West Africa & South Asia", "South Asia", "Matlab (Bangladesh)", "Covid",
  "Class 1: HPT, HD, Stroke, DM, KD (5.60%)\nClass 2: Dementia, Stroke (5.25%)\nClass 3: HPT, Stroke (40.13%)\nClass 4: HD, DM, HPT (21.69%)\nClass 5: Cancer, LD (13.40%)\nClass 6: Asthma, HPT (13.93%)", FALSE
)

# -----------------------------
# 2. ORDERING
# -----------------------------
plot_data <- plot_data %>%
  mutate(
    macro = factor(macro, levels = c("Southern & East Africa", "West Africa & South Asia")),
    period = factor(period, levels = c("Pre-Covid", "Covid"))
  )

left_order <- c(
  "Southern Africa",
  "Agincourt (South Africa)",
  "AHRI (South Africa)",
  "DIMAMO (South Africa)",
  "Karonga (Malawi)",
  "East Africa",
  "Siaya (Kenya)",
  "Harar (Ethiopia)",
  "Haramaya (Ethiopia)",
  "Kersa (Ethiopia)"
)

right_order <- c(
  "West Africa",
  "Nanoro (Burkina Faso)",
  "South Asia",
  "Dhaka (Bangladesh)",
  "Chakaria (Bangladesh)",
  "Matlab (Bangladesh)"
)

panel_levels <- c(
  paste("Southern & East Africa", rev(left_order), sep = "___"),
  paste("West Africa & South Asia", rev(right_order), sep = "___")
)

plot_data <- plot_data %>%
  mutate(
    site_panel = factor(paste(macro, site, sep = "___"), levels = panel_levels)
  )

side_labels <- plot_data %>%
  filter(!is_region_row) %>%
  distinct(macro, site, site_panel) %>%
  mutate(
    side_x = ifelse(macro == "Southern & East Africa", 0.40, 0.66)
  )

# -----------------------------
# 3. PLOTTING
# -----------------------------
p <- ggplot(plot_data, aes(x = period, y = site_panel)) +
  geom_tile(
    aes(fill = is_region_row),
    color = "black",
    linewidth = 0.8,
    height = 0.9,
    width = 0.68   # reduced from 0.92
  ) +
  scale_fill_manual(
    values = c("TRUE" = "grey90", "FALSE" = "white"),
    guide = "none"
  ) +
  geom_text(
    aes(label = text, fontface = ifelse(is_region_row, "bold", "bold")),
    family = "serif",
    size = 2.7,
    lineheight = 1.03
  ) +
  geom_text(
    data = side_labels,
    aes(x = side_x, y = site_panel, label = site),
    inherit.aes = FALSE,
    hjust = 1,
    family = "serif",
    size = 3.9
  ) +
  facet_wrap(~macro, ncol = 2, scales = "free_y") +
  scale_y_discrete(labels = function(x) rep("", length(x))) +
  scale_x_discrete(
    expand = expansion(mult = c(0.00, 0.80))  # more inner breathing room
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Latent Class Analysis: Disease Classes by HDSS and Period",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      family = "serif",
      size = 14,
      margin = margin(b = 14)
    ),
    strip.text = element_text(
      face = "bold",
      family = "serif",
      size = 14
    ),
    strip.background = element_blank(),
    axis.text.x = element_text(
      face = "bold",
      family = "serif",
      size = 14,
      color = "black"
    ),
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    panel.border = element_blank(),
    plot.margin = margin(15, 25, 15, 110),
    legend.position = "none"
  )

print(p)

ggsave(
  "LCA_Disease_Classes_by_HDSS_and_Period_more_gap.png",
  p,
  width = 15,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "LCA_Disease_Classes_by_HDSS_and_Period_more_gap.pdf",
  p,
  width = 15,
  height = 8.5,
  bg = "white"
)





################################################################
########                                        ################
########         PAM FINAL PLOT                 ################
########                                        ################
################################################################



library(ggplot2)
library(dplyr)
library(tibble)
library(stringr)

# -----------------------------
# 1. DATA PREPARATION
# -----------------------------
plot_data <- tribble(
  ~macro, ~region, ~site, ~period, ~text, ~is_region_row,
  
  # ==========================================
  # LEFT PANEL: Southern & East Africa
  # ==========================================
  "Southern & East Africa", "Southern Africa", "Southern Africa", "Pre-Covid", "Southern Africa", TRUE,
  "Southern & East Africa", "Southern Africa", "Southern Africa", "Covid",     "Southern Africa", TRUE,
  
  "Southern & East Africa", "Southern Africa", "Agincourt (South Africa)", "Pre-Covid",
  "Cluster 1: HPT, Stroke (37.82%) | Cluster 2: TB, HIV (10.33%)\nCluster 3: HIV, Asthma (12.38%) | Cluster 4: DM, HPT (29.04%)\nCluster 5: TB, DM (4.97%) | Cluster 6: Cancer, HIV (5.46%)", FALSE,
  "Southern & East Africa", "Southern Africa", "Agincourt (South Africa)", "Covid",
  "Cluster 1: TB, HIV (10.77%) | Cluster 2: Cancer, HPT (11.86%)\nCluster 3: HPT, DM (27.24%) | Cluster 4: HIV, HPT (15.11%)\nCluster 5: HPT, Stroke (29.50%) | Cluster 6: DM, HIV (5.52%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "AHRI (South Africa)", "Pre-Covid",
  "Cluster 1: KD, HPT (7.21%) | Cluster 2: HPT, Stroke (27.96%)\nCluster 3: HIV, TB (13.98%) | Cluster 4: TB, LD (15.49%)\nCluster 5: DM, HPT (20.57%) | Cluster 6: Cancer, Dementia (14.78%)", FALSE,
  "Southern & East Africa", "Southern Africa", "AHRI (South Africa)", "Covid",
  "Cluster 1: HPT, DM (22.30%) | Cluster 2: Dementia, HPT (20.57%)\nCluster 3: HPT, Stroke (35.78%) | Cluster 4: DM, Dementia (6.07%)\nCluster 5: TB, HIV (11.43%) | Cluster 6: Cancer, HPT (3.86%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "DIMAMO (South Africa)", "Pre-Covid",
  "Cluster 1: Dementia, HD (19.16%) | Cluster 2: DM, HPT (24.68%)\nCluster 3: HPT, Stroke (18.83%) | Cluster 4: HIV, TB (18.18%)\nCluster 5: Cancer, HIV (9.74%) | Cluster 6: COPD, HPT (9.42%)", FALSE,
  "Southern & East Africa", "Southern Africa", "DIMAMO (South Africa)", "Covid",
  "Cluster 1: HPT, Stroke (31.26%) | Cluster 2: DM, TB (21.84%)\nCluster 3: HIV, TB (7.71%) | Cluster 4: TB, Asthma (4.93%)\nCluster 5: HPT, DM (28.27%) | Cluster 6: Cancer, HPT (6.00%)", FALSE,
  
  "Southern & East Africa", "Southern Africa", "Karonga (Malawi)", "Pre-Covid",
  "Cluster 1: HIV, TB (16.50%) | Cluster 2: HPT, Stroke (30.50%)\nCluster 3: DM, HPT (18.00%) | Cluster 4: LD, HD (18.50%)\nCluster 5: Epilepsy, Dementia (6.50%) | Cluster 6: Asthma, Cancer (10.00%)", FALSE,
  "Southern & East Africa", "Southern Africa", "Karonga (Malawi)", "Covid",
  "Cluster 1: HPT, Stroke, Dementia (20.00%) | Cluster 2: HPT, HD (22.86%)\nCluster 3: DM, HPT (19.29%) | Cluster 4: LD, HD (9.64%)\nCluster 5: HIV, TB (28.21%)", FALSE,
  
  "Southern & East Africa", "East Africa", "East Africa", "Pre-Covid", "East Africa", TRUE,
  "Southern & East Africa", "East Africa", "East Africa", "Covid",     "East Africa", TRUE,
  
  "Southern & East Africa", "East Africa", "Siaya (Kenya)", "Pre-Covid",
  "Cluster 1: TB, HPT (9.20%) | Cluster 2: HD, HPT (21.30%)\nCluster 3: HIV, TB (20.00%) | Cluster 4: DM, HPT (15.30%)\nCluster 5: Cancer, HPT (14.20%) | Cluster 6: HPT, Stroke (19.93%)", FALSE,
  "Southern & East Africa", "East Africa", "Siaya (Kenya)", "Covid",
  "Cluster 1: TB, HIV (15.83%) | Cluster 2: Cancer, HIV (14.39%)\nCluster 3: KD, COPD (16.96%) | Cluster 4: DM, HPT (19.67%)\nCluster 5: HPT, Stroke (29.69%) | Cluster 6: Epilepsy, HIV (3.47%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Harar (Ethiopia)", "Pre-Covid",
  "Cluster 1: DM, HPT (20.07%) | Cluster 2: HPT, Stroke (21.05%)\nCluster 3: Cancer, TB (22.70%) | Cluster 4: HD, HPT (17.11%)\nCluster 5: KD, HPT (11.18%) | Cluster 6: LD, HPT (7.89%)", FALSE,
  "Southern & East Africa", "East Africa", "Harar (Ethiopia)", "Covid",
  "Cluster 1: DM, HPT (19.25%) | Cluster 2: LD, Cancer (22.59%)\nCluster 3: HD, HPT (17.15%) | Cluster 4: TB, HIV (7.11%)\nCluster 5: HPT, Stroke (23.43%) | Cluster 6: KD, DM (10.46%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Haramaya (Ethiopia)", "Pre-Covid",
  "Cluster 1: KD, LD (17.92%) | Cluster 2: HD, KD (19.81%)\nCluster 3: LD, TB (26.42%) | Cluster 4: HPT, DM (12.26%)\nCluster 5: Cancer, LD (16.04%) | Cluster 6: TB, HIV (7.55%)", FALSE,
  "Southern & East Africa", "East Africa", "Haramaya (Ethiopia)", "Covid",
  "Cluster 1: Cancer, LD (12.50%) | Cluster 2: HD, KD (20.54%)\nCluster 3: TB, HPT (12.95%) | Cluster 4: KD, LD (22.32%)\nCluster 5: Asthma, Epilepsy (14.73%) | Cluster 6: LD, TB (16.96%)", FALSE,
  
  "Southern & East Africa", "East Africa", "Kersa (Ethiopia)", "Pre-Covid",
  "Cluster 1: KD, HD (28.61%) | Cluster 2: HD, Asthma (16.81%)\nCluster 3: Cancer, HD (10.62%) | Cluster 4: HPT, Asthma (17.70%)\nCluster 5: LD, TB (18.88%) | Cluster 6: TB, HD (7.37%)", FALSE,
  "Southern & East Africa", "East Africa", "Kersa (Ethiopia)", "Covid",
  "Cluster 1: HD, KD (21.70%) | Cluster 2: TB, HIV (5.97%)\nCluster 3: LD, KD (24.53%) | Cluster 4: KD, DM (22.64%)\nCluster 5: Cancer, HIV (6.29%) | Cluster 6: Asthma, HPT (18.87%)", FALSE,
  
  # ==========================================
  # RIGHT PANEL: West Africa & South Asia
  # ==========================================
  "West Africa & South Asia", "West Africa", "West Africa", "Pre-Covid", "West Africa", TRUE,
  "West Africa & South Asia", "West Africa", "West Africa", "Covid",     "West Africa", TRUE,
  
  "West Africa & South Asia", "West Africa", "Nanoro (Burkina Faso)", "Pre-Covid",
  "Cluster 1: Epilepsy, HPT (15.34%) | Cluster 2: HPT, HD (26.38%)\nCluster 3: HD, TB (9.20%) | Cluster 4: LD, TB (25.15%)\nCluster 5: Asthma, TB (14.11%) | Cluster 6: Dementia, HPT (9.82%)", FALSE,
  "West Africa & South Asia", "West Africa", "Nanoro (Burkina Faso)", "Covid",
  "Cluster 1: HPT, DM (33.73%) | Cluster 2: TB, Cancer (27.81%)\nCluster 3: HD, HPT (12.43%) | Cluster 4: Asthma, HPT (10.65%)\nCluster 5: Epilepsy, TB (8.88%) | Cluster 6: Dementia, TB (6.51%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "South Asia", "Pre-Covid", "South Asia", TRUE,
  "West Africa & South Asia", "South Asia", "South Asia", "Covid",     "South Asia", TRUE,
  
  "West Africa & South Asia", "South Asia", "Dhaka (Bangladesh)", "Pre-Covid",
  "No data for the period", FALSE,
  "West Africa & South Asia", "South Asia", "Dhaka (Bangladesh)", "Covid",
  "Cluster 1: HPT, Stroke, DM, HD (67.39%) | Cluster 2: Asthma, Cancer (32.61%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "Chakaria (Bangladesh)", "Pre-Covid",
  "No data for the period", FALSE,
  "West Africa & South Asia", "South Asia", "Chakaria (Bangladesh)", "Covid",
  "Cluster 1: HD, Asthma (16.70%) | Cluster 2: HPT, Stroke, HD (33.40%)\nCluster 3: HPT, Asthma (9.01%) | Cluster 4: Asthma, COPD (12.01%)\nCluster 5: Cancer, LD (14.63%) | Cluster 6: DM, HPT (14.26%)", FALSE,
  
  "West Africa & South Asia", "South Asia", "Matlab (Bangladesh)", "Pre-Covid",
  "Cluster 1: Asthma, COPD (18.13%) | Cluster 2: Stroke, HPT (12.46%)\nCluster 3: HPT, DM, HD, Stroke (39.42%) | Cluster 4: HPT, Cancer (11.45%)\nCluster 5: HD, Cancer (5.63%) | Cluster 6: Cancer, LD (12.91%)", FALSE,
  "West Africa & South Asia", "South Asia", "Matlab (Bangladesh)", "Covid",
  "Cluster 1: Stroke, HPT (13.86%) | Cluster 2: Cancer, Asthma (14.24%)\nCluster 3: HD, HPT, Stroke, DM (40.10%) | Cluster 4: DM, HPT (11.44%)\nCluster 5: HPT, Asthma (14.87%) | Cluster 6: Dementia, Stroke (5.49%)", FALSE
)

# -----------------------------
# 2. ORDERING
# -----------------------------
plot_data <- plot_data %>%
  mutate(
    macro = factor(macro, levels = c("Southern & East Africa", "West Africa & South Asia")),
    period = factor(period, levels = c("Pre-Covid", "Covid"))
  )

left_order <- c(
  "Southern Africa",
  "Agincourt (South Africa)",
  "AHRI (South Africa)",
  "DIMAMO (South Africa)",
  "Karonga (Malawi)",
  "East Africa",
  "Siaya (Kenya)",
  "Harar (Ethiopia)",
  "Haramaya (Ethiopia)",
  "Kersa (Ethiopia)"
)

right_order <- c(
  "West Africa",
  "Nanoro (Burkina Faso)",
  "South Asia",
  "Dhaka (Bangladesh)",
  "Chakaria (Bangladesh)",
  "Matlab (Bangladesh)"
)

panel_levels <- c(
  paste("Southern & East Africa", rev(left_order), sep = "___"),
  paste("West Africa & South Asia", rev(right_order), sep = "___")
)

plot_data <- plot_data %>%
  mutate(
    site_panel = factor(paste(macro, site, sep = "___"), levels = panel_levels)
  )

side_labels <- plot_data %>%
  filter(!is_region_row) %>%
  distinct(macro, site, site_panel) %>%
  mutate(
    side_x = ifelse(macro == "Southern & East Africa", 0.40, 0.52)
  )

# -----------------------------
# 3. PLOTTING
# -----------------------------
p <- ggplot(plot_data, aes(x = period, y = site_panel)) +
  geom_tile(
    aes(fill = is_region_row),
    color = "black",
    linewidth = 0.9,
    height = 0.9,
    width = 0.88
  ) +
  scale_fill_manual(
    values = c("TRUE" = "grey90", "FALSE" = "white"),
    guide = "none"
  ) +
  geom_text(
    aes(label = text, fontface = ifelse(is_region_row, "bold", "bold")),
    family = "serif",
    size = 2.5,
    lineheight = 1.03
  ) +
  geom_text(
    data = side_labels,
    aes(x = side_x, y = site_panel, label = site),
    inherit.aes = FALSE,
    hjust = 1,
    family = "serif",
    size = 4.0
  ) +
  facet_wrap(~macro, ncol = 2, scales = "free_y") +
  scale_y_discrete(labels = function(x) rep("", length(x))) +
  scale_x_discrete(
    expand = expansion(mult = c(0.00, 0.80))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = "PAM: Disease Clusters by HDSS and Period",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      family = "serif",
      size = 14,
      margin = margin(b = 14)
    ),
    strip.text = element_text(
      face = "bold",
      family = "serif",
      size = 14
    ),
    strip.background = element_blank(),
    axis.text.x = element_text(
      face = "bold",
      family = "serif",
      size = 14,
      color = "black"
    ),
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    panel.border = element_blank(),
    plot.margin = margin(15, 25, 15, 110),
    legend.position = "none"
  )

print(p)

ggsave(
  "PAM_Disease_Clusters_by_HDSS_and_Period.png",
  p,
  width = 16,
  height = 9,
  dpi = 300,
  bg = "white"
)

ggsave(
  "PAM_Disease_Clusters_by_HDSS_and_Period.pdf",
  p,
  width = 16,
  height = 9,
  bg = "white"
)


































































































































































































































































