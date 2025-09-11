#Loading packages
library(AzureStor)
library(dplyr)
library(ggplot2)
library(tableone)
library(lubridate)
library(data.table)
library(tidyr)
library(stringr)
library(purrr)
library(knitr)
library(mice)
library(readxl)
library(forcats)
library(gtsummary)


gdm_data <- read_excel(temp_file)

## rename oggt columns
gdm_data <-gdm_data %>% rename(Ogtt1hr = GTT2G_1860, ogttTwohr =GTT2G_1870,ogttFasting=OSULLIVAN_0610)
ogtt_data <-gdm_data %>% select(PatientID,VisitID,ServiceDateTime,Ogtt1hr,ogttTwohr,ogttFasting) %>%
  filter(!(is.na(Ogtt1hr) & is.na(ogttTwohr) & is.na(ogttFasting)))

#Categorize gdm and overt status
ogtt_data <- ogtt_data %>%
  mutate(
    Ogtt1hr = as.numeric(Ogtt1hr),
    ogttTwohr = as.numeric(ogttTwohr),
    ogttFasting = as.numeric(ogttFasting)
  ) %>%
  mutate(
    GDM_status = case_when(
      (ogttFasting >= 5.1 & ogttFasting<7.0) |
        (Ogtt1hr >= 10) |
        (ogttTwohr) >= 8.5 ~ "Yes",
      TRUE ~ "No"
    ),
    overt_status = case_when(
      ogttFasting >7.0 ~ "Yes",TRUE ~ "No"
    )
  )
# We are missing a 2hr overt diabetes of 11.1 

ogtt_no_overt <- ogtt_data %>% filter(overt_status == "No")

#1. Generate the OGTT population based data
patientIDs<- ogtt_no_overt %>% select(PatientID) %>% distinct()
ogtt_full_data <-gdm_data %>% filter(PatientID %in% patientIDs$PatientID)

#Create pWs
# For patients without EDD, use OGTT logic of 42 weeks apart belong to same pregnancy window
#Handle patients without EDD using OGTT spacing logic:
#Assign groups where OGTTs > 42 weeks apart are different pregnancies.
#Get the earliest OGTT per group.
#Create a 48-week (Â±24) window around each earliest OGTT to infer pregnancy window and assign PregnancyWindowID accordingly.

setDT(ogtt_full_data)
# Define window length ±28 weeks
window_weeks <- 28
window_days <- window_weeks * 7  

# Filter visits with OGTT tests (any of the OGTT values not NA)
ogtt_visits <- ogtt_full_data[!is.na(ServiceDateTime) & (!is.na(Ogtt1hr) | !is.na(ogttTwohr) | !is.na(ogttFasting))]
setorder(ogtt_visits, PatientID, ServiceDateTime)

#Assign windows
assign_windows <- function(dt) {
  windows <- list()
  window_num <- 0
  WindowNumber <- integer(nrow(dt))
  for (i in seq_len(nrow(dt))) {
    current_date <- dt$ServiceDateTime[i]
    assigned <- FALSE
    for (j in seq_along(windows)) {
      if (current_date >= windows[[j]][1] && current_date <= windows[[j]][2]) {
        WindowNumber[i] <- j
        assigned <- TRUE
        break
      }
    }
    if (!assigned) {
      window_num <- window_num + 1
      windows[[window_num]] <- c(current_date - window_days, current_date + window_days)
      WindowNumber[i] <- window_num
    }
  }
  dt_new <- copy(dt)
  dt_new[, WindowNumber := WindowNumber]
  dt_new[, PregnancyWindowID := paste0(unique(dt$PatientID), "_PW", WindowNumber)]
  return(dt_new)
}


#For each PatientID, return the data with windows assigned
ogtt_windows_assigned <- ogtt_visits[, assign_windows(.SD), by = PatientID]
setorder(ogtt_windows_assigned, PatientID, ServiceDateTime)

#Prepare windows table with start and end dates for each patient's windows
#Extract start and end dates for each window from the assigned OGTT visits
pregnancy_windows <- ogtt_windows_assigned[, .(
  start = min(ServiceDateTime) - window_days,
  end = max(ServiceDateTime) + window_days), by = .(PatientID, WindowNumber, PregnancyWindowID)]

# Assign ALL visits in ogtt_full_data to pregnancy windows based on ServiceDateTime
# Prepare all visits data with interval columns (start = end = ServiceDateTime)
visits <- copy(ogtt_full_data)
visits[, `:=`(start = ServiceDateTime, end = ServiceDateTime)]

# Prepare pregnancy_windows for interval join
pregnancy_windows[, `:=`(start = as.Date(start), end = as.Date(end))]
setkey(pregnancy_windows, PatientID, start, end)
setkey(visits, PatientID, start, end)

# Convert start/end columns to Date or POSIXct, if needed
visits[, `:=`(start = as.Date(start), end = as.Date(end))]
pregnancy_windows[, `:=`(start = as.Date(start), end = as.Date(end))]

# Set keys for interval join
setkey(visits, PatientID, start, end)
setkey(pregnancy_windows, PatientID, start, end)

# Now do interval join
matches <- foverlaps(visits, pregnancy_windows, type = "within", nomatch = 0L)

#Visits not matched to any pregnancy window get "NoWindow"
# Find visits without windows
no_window_visits <- visits[!matches, on = .(PatientID, start, end)]
no_window_visits[, `:=`(
  WindowNumber = NA_integer_,
  PregnancyWindowID = "NoWindow"
)]

#Combine matched and unmatched visits
final_data <- rbindlist(list(matches,no_window_visits), fill = TRUE)

# Clean and reorder columns as needed
# For example, keep original columns + PregnancyWindowID
final_data <- final_data[, .(
  PatientID,
  VisitID,
  ServiceDateTime,
  Ogtt1hr,
  ogttTwohr,
  ogttFasting,
  PregnancyWindowID
)]

setorder(final_data, PatientID, ServiceDateTime)

# final_data now has pregnancy windows assigned as per your logic
# Visits outside ±28 weeks windows get "NoWindow"

# Filter to keep only rows with a valid PregnancyWindowID (not "NoWindow")
final_data_filtered <- final_data[PregnancyWindowID != "NoWindow"]
setorder(final_data_filtered, PatientID, ServiceDateTime)

# Filter those visits and PW with ogtt data only
final_data_ogtt_only <- final_data[!is.na(Ogtt1hr) | !is.na(ogttTwohr) | !is.na(ogttFasting)]
setorder(final_data_ogtt_only, PatientID, ServiceDateTime)


# Keep patients with one window OR first window only
# Filter to first window per patient, then pick row with full ogtt data from it
filtered_data <- final_data_ogtt_only[
  , {
    pw_data <- .SD[PregnancyWindowID == unique(PregnancyWindowID)[1]]
    complete_row <- pw_data[!is.na(Ogtt1hr) & !is.na(ogttTwohr) & !is.na(ogttFasting)]
    if (nrow(complete_row) > 0) {
      complete_row[1]  
    } else {
      pw_data[1]       
    }
  }, 
  by = PatientID
]

View(filtered_data) # 3147

#Viewing
# Calculate number of windows per patient
windows_per_patient <- final_data[, .(
  NumWindows = uniqueN(PregnancyWindowID[PregnancyWindowID != "NoWindow"])
), by = PatientID]

# Get patients with >1 window
patients_multiple_pw <- windows_per_patient[NumWindows > 1, PatientID]

# Filter data for these patients excluding 'NoWindow'
final_data_multiple_pw <- final_data_ogtt_only[PatientID %in% patients_multiple_pw & PregnancyWindowID != "NoWindow"]
setorder(final_data_multiple_pw, PatientID, ServiceDateTime)
View(final_data_multiple_pw)

#Use patients IDs from PW to get patient IDs for filtering data
patientIDs<- filtered_data %>% select(PatientID) %>% distinct()
ogtt_full_dataset <- gdm_data %>% filter(PatientID %in% patientIDs$PatientID)

#Demographics
Demographics <- ogtt_full_dataset %>%
  select(PatientID,Birthdate,ServiceDateTime, Name...9,Name...10,EducationLevel,SocialEducationLevel,MaritalStatus,OccupationalStatus) %>% 
  mutate(Age = as.numeric(format(ServiceDateTime, "%Y")) - as.numeric(format(Birthdate, "%Y")))%>%
  rename(Religion = Name...10, Ethnicity = Name...9) %>%
  group_by(PatientID) %>%
  select(-Birthdate,-ServiceDateTime)%>%
  summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))

#Vitals
Vitals_data<-ogtt_full_dataset %>% select(PatientID,ServiceDateTime,BMI, BMIClass, BSA, Height, Weight,BP,Temperature)

Vitals_data <-  Vitals_data %>% mutate(
  Height = str_remove_all(Height, "[{}]"),
  Weight = str_remove_all(Weight, "[{}]")
) %>%
  separate(Height, into = c("Height_Part1", "Height_Part2"), sep = "\\|", convert = TRUE) %>%
  separate(Weight, into = c("Weight_Part1", "Weight_Part2"), sep = "\\|", convert = TRUE) %>%
  mutate(height_m = Height_Part1 / 100) %>%
  mutate(Weight_kg = Weight_Part1 / 1000)

#Invalid height and weight
Updated_heights <- Vitals_data %>%
  group_by(PatientID) %>%
  summarise(
    Valid_height = case_when(
      all(is.na(height_m)) ~ NA_real_,
      all(height_m < 1, na.rm = TRUE) ~ first(height_m, na.rm = TRUE),
      all(height_m > 2, na.rm = TRUE) ~ min(height_m, na.rm = TRUE),
      any(height_m >= 1 & height_m <= 2, na.rm = TRUE) ~ first(height_m[height_m >= 1 & height_m <= 2], na.rm = TRUE),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()
#how many
Updated_heights %>%
  summarise(
    less_than_1 = sum(Valid_height < 1, na.rm = TRUE), #0
    greater_than_2m = sum(Valid_height > 2, na.rm = TRUE), #5
    total = n()
  )

#merging updated heights
Vitals_data <- Vitals_data %>%
  left_join(Updated_heights, by = "PatientID") %>%
  mutate(
    height_m = ifelse(is.na(height_m) | height_m < 1, Valid_height, height_m),
    height_m = ifelse(height_m > 2 & Valid_height <= 2, Valid_height, height_m),
    height_m = ifelse(height_m > 2 & Valid_height > 2, NA, height_m)
  ) %>%
  select(-Valid_height,-Height_Part1,-Height_Part2)

#Invalid weights
Updated_weights <- Vitals_data %>%
  group_by(PatientID) %>%
  summarise(
    Valid_weight = case_when(
      all(is.na(Weight_kg)) ~ NA_real_,
      all(Weight_kg < 35, na.rm = TRUE) ~ first(Weight_kg, na.rm = TRUE),
      any(Weight_kg >= 35, na.rm = TRUE) ~ first(Weight_kg[Weight_kg >= 35], na.rm = TRUE),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()

#Count 
Updated_weights %>%
  summarise(less_than_35 = sum(Valid_weight < 35, na.rm = TRUE),total = n())

#Merge updated weights
Vitals_data <- Vitals_data %>%
  left_join(Updated_weights, by = "PatientID") %>%
  mutate(
    Weight_kg = ifelse(is.na(Weight_kg) | Weight_kg < 35, Valid_weight, Weight_kg)
  ) %>%
  select(-Valid_weight,-Weight_Part1,-Weight_Part2)

#Calculate bmi ( Ask whether to impute BMI or h/W)
Vitals_data <- Vitals_data %>%
  mutate(
    BMI_calculated = ifelse(!is.na(Weight_kg) & !is.na(height_m) & height_m > 0,
                            round(Weight_kg / (height_m^2),1),
                            NA),
    BMI_calculated = ifelse(is.na(BMI_calculated) & !is.na(BMI),
                            BMI,
                            BMI_calculated)) 

#Select first 
First_Vitals_data<-Vitals_data%>%
  group_by(PatientID) %>%
  arrange(is.na(ServiceDateTime), ServiceDateTime, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()

#Temperature and BP separation
First_Vitals_data<- First_Vitals_data %>% 
  mutate(
    Temperature = str_remove_all(Temperature, "[{}]"),
    BP = str_remove_all(BP, "[{}]"),
  ) %>%
  separate(BP, into = c("BP_systolic", "BP_diastolic"), sep = "/", convert = TRUE)%>%
  separate(Temperature, into = c("Temp_DC", "Temp_FR"), sep = "\\|", convert = TRUE) %>%
  select(-Temp_FR)

#Medical history
Medical_history <-ogtt_full_dataset %>% select(PatientID,Diabetes...11,Diabetes...64,
                                               FamDiabetes,FamHypertension,PARA,Hypertension...12,Hypertension...65,
                                               Gravida,StillBirth,BirthControlMethod,OnBirthControlAtConception,
                                               CurrentlyPregnant,TermPregnancy)%>%
  group_by(PatientID) %>%
  summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))

#Lifestyle
Lifestyle_data <- ogtt_full_dataset %>% select(PatientID,SmokingStatus,DrugUse,AlcoholType,AlcoholFrequency,CaffeineIntake) %>% 
  group_by(PatientID) %>%summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))

#lab
Lab_data<-ogtt_full_data %>% select(PatientID,ServiceDateTime,HemoglobinA1C,HemoglobinA1C_IFCC,
                                    TriiodothyronineT3Free,FreeT4,TSH,Iron)%>%
  group_by(PatientID) %>%
  arrange(is.na(ServiceDateTime), ServiceDateTime, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()%>%
  select(-ServiceDateTime)


# Function to calculate and plot missingness
plot_missingness <- function(df, df_name = "Dataset") {
  missing_df <- df %>%
    summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%  # percent missing
    pivot_longer(cols = everything(), names_to = "variable", values_to = "missing_pct") %>%
    arrange(desc(missing_pct))
  
  print(paste("Missingness for", df_name))
  print(missing_df)
  
  # Plot
  ggplot(missing_df, aes(x = reorder(variable, -missing_pct), y = missing_pct)) +
    geom_col(fill = "steelblue") +
    geom_text(aes(label = sprintf("%.1f%%", missing_pct)), vjust = -0.5, size = 3.5) +
    
    labs(
      title = paste("Missingness (%) in", df_name),
      x = "Variable",
      y = "Percent Missing"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) + 
    ylim(0, max(missing_df$missing_pct, na.rm = TRUE) + 5)
  
}
plot_missingness(Demographics, "Demographics")
plot_missingness(First_Vitals_data, "Vitals")
plot_missingness(Medical_history, "Medical History")
plot_missingness(Lifestyle_data, "Lifestyle")
plot_missingness(Lab_data, "Lab Data")

##pregnancy_details<-gdm_ogtt_results_full_data %>% select(PatientID,ServiceDateTime,MenstrualHistory,FirstEverPregnancy,ANTA_ANC,ANTA_AP,ANTA_AU,ANTA_B,ANTA_DA,ANTA_DP,ANTA_DR,ANTA_GYN,SABC,OBDATC)
##Confirm with julius   
#Merge filtered data ???

Full_data <- filtered_data %>%
  left_join(First_Vitals_data, by = "PatientID") %>%
  left_join(Demographics, by = "PatientID") %>%
  left_join(Medical_history, by = "PatientID") %>%
  left_join(Lifestyle_data, by = "PatientID") %>%
  left_join(Lab_data, by = "PatientID")

#Find variables less than 40% missingness
Final_variables <- Full_data %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Missing_Percentage") %>%
  filter(Missing_Percentage < 40)

Final_dataset <- Full_data %>%
  select(all_of(Final_variables$Variable))


#categorizegdm -select gdmstuats
Final_dataset <- Final_dataset %>%
  mutate(
    Ogtt1hr = as.numeric(Ogtt1hr),
    ogttTwohr = as.numeric(ogttTwohr),
    ogttFasting = as.numeric(ogttFasting)
  ) %>%
  mutate(
    GDM_status = case_when(
      ogttFasting >= 5.1 & ogttFasting<7.0 |
        Ogtt1hr >= 10 |
        ogttTwohr >= 8.5 ~ "Yes",
      TRUE ~ "No"
    )) %>%
  select(-Ogtt1hr,-ogttTwohr,-ogttFasting)


# Run Misingness plot 
missing_data_plot <- Final_dataset %>%  summarise(across(everything(), ~mean(is.na(.)) * 100)) %>%
  pivot_longer(cols = everything(), names_to = "Column", values_to = "MissingPercent")


# # Plot with labels on top of bars
ggplot(missing_data_plot, aes(x = Column, y = MissingPercent)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = sprintf("%.1f%%", MissingPercent)), vjust = -0.5, size = 3.5) +
  labs(
    title = "Percentage of Missing Data by Variable",
    x = "Variable",
    y = "Missing Data (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  ylim(0, max(missing_data_plot$MissingPercent, na.rm = TRUE) + 5)

#Select data for imputation #Do we add Patient ID?
Final_dataset1 <- Final_dataset %>%
  select(BSA,BP_systolic,BP_diastolic,Temp_DC,Age,BMI_calculated,Ethnicity,EducationLevel,PARA,Gravida,GDM_status) 
Final_dataset1 <- Final_dataset1 %>%
  mutate(across(where(is.character), as.factor))

#Imputation ; explore more imputation 
gdm.data.imp.method <- make.method(Final_dataset1)
gdm.imp <- mice(Final_dataset1, method = gdm.data.imp.method, m = 1, seed = 6082023)
gdm.imp.data<-complete(gdm.imp, 1)

View(gdm.imp.data)

#Categorize age,BMI,BP
Analysis_pop <- gdm.imp.data %>%
  mutate(
    Age_Cat = case_when(
      Age < 15 ~ "<15",
      Age >= 15 & Age<= 24 ~ "15-24",
      Age >= 25 & Age <= 34 ~ "25-34",
      Age >= 35 & Age <= 44 ~ "35-44",
      Age >= 45 & Age <= 54 ~ "45-54",
      Age >= 55 ~ ">=55",
      TRUE ~ NA_character_
    ))
#categorize BMI
Analysis_pop <- Analysis_pop %>%
  mutate (
    BMI_Indicator = case_when(
      BMI_calculated < 18.5 ~ "Underweight",
      BMI_calculated >= 18.5 & BMI_calculated <= 24.9 ~ "Normal weight",
      BMI_calculated >= 25.0 & BMI_calculated <= 29.9 ~ "Overweight",
      BMI_calculated >= 30.0 & BMI_calculated <= 39.9 ~ "Obesity",
      BMI_calculated >= 40.0 ~ "Extreme Obesity",
      TRUE ~ NA_character_
    )
  )

#Categorize BP 
Analysis_pop <- Analysis_pop %>%
  mutate(
    BP_category = case_when(
      BP_systolic < 90 & BP_diastolic < 60 ~ "Hypotension",
      BP_systolic >= 90 & BP_systolic <= 119 & BP_diastolic >= 60 & BP_diastolic <= 79 ~ "Normal",
      BP_systolic >= 120 & BP_systolic <= 129 & BP_diastolic < 80 ~ "Elevated",
      (BP_systolic >= 130 & BP_systolic <= 139) | (BP_diastolic >= 80 & BP_diastolic <= 89) ~ "Stage 1 Hypertension",
      BP_systolic >= 140 | BP_diastolic >= 90 ~ "Stage 2 Hypertension",
      TRUE ~ NA_character_
    )
  )


#Check for normality
# Select numeric variables
numeric_vars <- Analysis_pop %>% select(where(is.numeric))

# Apply Shapiro-Wilk test to each <5000 observations
shapiro_results <- lapply(numeric_vars, function(x) {
  x <- na.omit(x)
  if (length(x) >= 3 && length(x) <= 5000) {
    shapiro.test(x)$p.value
  } else {
    NA  
  }
})

# Convert to data frame
shapiro_table <- data.frame(
  Variable = names(shapiro_results),
  Shapiro_p = unlist(shapiro_results)
) %>%
  mutate(
    Normality = case_when(
      is.na(Shapiro_p) ~ "Not tested",
      Shapiro_p < 0.05 ~ "Non-normal",
      TRUE ~ "Normal"
    )
  )

# View result
print(shapiro_table)


#Categories
#Ensure GDM is factor with levels "Yes" and "No"
Analysis_pop$GDM_status <- factor(Analysis_pop$GDM_status, levels = c("Yes", "No"))

# Get all categorical variables (excluding GDM)
cat_vars <- Analysis_pop %>%
  select(where(~ is.factor(.) || is.character(.))) %>%
  select(-GDM_status) %>%
  names()

# Function to generate summary for one variable
summarize_categorical <- function(varname) {
  data <- Analysis_pop %>%
    select(GDM_status, !!sym(varname)) %>%
    filter(!is.na(.[[varname]])) %>%
    group_by(GDM_status, Category = .data[[varname]]) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(GDM_status) %>%
    mutate(pct = round(100 * n / sum(n), 1)) %>%
    ungroup()
  return(data)
}

# Apply the summary function to all categorical variables
all_cat_summary <- map_dfr(cat_vars, function(var) {
  summarize_categorical(var) %>%
    mutate(Variable = var)  # Keep track of which variable this summary is for
})

# Reorder columns for readability
all_cat_summary <- all_cat_summary %>%
  select(Variable, GDM_status, Category, n, pct)

# View the summary
print(all_cat_summary, n = 100)



library(ggplot2)

# Ensure variables are factors
Analysis_pop <- Analysis_pop %>%
  mutate(across(all_of(cat_vars), as.factor))

# Example for one variable
ggplot(Analysis_pop, aes(x = Ethnicity, fill = GDM_status)) +
  geom_bar(position = "dodge") +  # side-by-side bars
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    x = "Ethnicity",
    y = "Count",
    fill = "GDM Status",
    title = "Distribution of Ethnicity by GDM Status"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



##Continuous variables
# Function to summarize one variable #add code for max and min
summarize_continuous <- function(data, var, group_var = "GDM_status") {
  data %>%
    group_by(.data[[group_var]]) %>%
    summarise(
      Mean_SD = sprintf("%.1f ± %.1f", mean(.data[[var]], na.rm = TRUE), sd(.data[[var]], na.rm = TRUE)),
      Median_IQR = {
        q <- quantile(.data[[var]], probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
        sprintf("%.1f (%.1f-%.1f)", q[2], q[1], q[3])
      },
      Min_Max = sprintf("%.1f - %.1f", min(.data[[var]], na.rm = TRUE), max(.data[[var]], na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    mutate(Variable = var) %>%
    select(Variable, everything())}

# Apply to all continuous variables
cont_vars <- Analysis_pop %>%
  select(where(is.numeric)) %>%
  names()

# Run summary for each variable
summary_cont <- lapply(cont_vars, function(var) summarize_continuous(Analysis_pop, var)) %>%
  bind_rows()

# View table
print(summary_cont)


#Regression
library(broom)

# Get predictor variable names
predictors <- Analysis_pop %>%
  select(-GDM_status) %>%
  names()

# Function to run logistic regression and return ORs
run_logistic <- function(var) {
  formula <- as.formula(paste("GDM_status ~", var))  # Change "GDM" to correct column name
  model <- glm(formula, data = Analysis_pop, family = binomial)
  
  broom::tidy(model, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(Variable = var) %>%
    select(Variable, term, estimate, conf.low, conf.high, p.value)
}


# Apply to all predictors
logistic_results <- lapply(predictors, run_logistic) %>%
  bind_rows()

# Clean column names and format output
logistic_results_clean <- logistic_results %>%
  mutate(
    OR = round(estimate, 2),
    CI = paste0(round(conf.low, 2), "-", round(conf.high, 2)),
    p.value = signif(p.value, 3)
  ) %>%
  select(Variable, term, OR, CI, p.value)

# View result
print(logistic_results_clean)




#Categorize BSA
#Se analysis

# List of variables to compare
vars <- c("Age", "BMI_calculated", "GestationalAgeWeeks", "Weight_kg", "height_m")

# Add source column to distinguish datasets
pre_imp <- standardized_analysis_data1 %>%
  select(all_of(vars)) %>%
  mutate(Source = "Pre-Imputation")

post_imp <- gdm.imp.data %>%
  select(all_of(vars)) %>%
  mutate(Source = "Post-Imputation")

# Combine datasets for plotting and summary
combined_data <- bind_rows(pre_imp, post_imp)

# ====== 1. Summary statistics ======
summary_stats <- Final_dataset1 %>%
  pivot_longer(-Source, names_to = "Variable", values_to = "Value") %>%
  group_by(Source, Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Mean = round(mean(Value, na.rm = TRUE), 2),
    Median = round(median(Value, na.rm = TRUE), 2),
    SD = round(sd(Value, na.rm = TRUE), 2),
    .groups = "drop"
  )

print(summary_stats)      
