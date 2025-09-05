library(AzureStor)
library(dplyr)
library(ggplot2)
library(gtsummary)
library(tableone)
library(lubridate)
library(data.table)
library(tidyr)
library(stringr)
library(purrr)
library(knitr)
library(mice)
library(readxl)
*******
### rename oggt columns
gdm_data <-gdm_data %>% rename(Ogtt1hr = GTT2G_1860, ogttTwohr =GTT2G_1870,ogttFasting=OSULLIVAN_0610)

ogtt_data <-gdm_data %>% select(PatientID,VisitID,ServiceDateTime,Ogtt1hr,ogttTwohr,ogttFasting) %>%
  filter(!(is.na(Ogtt1hr) & is.na(ogttTwohr) & is.na(ogttFasting)))

#Categroize gdm status
ogtt_data <- ogtt_data %>%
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
    ),
    overt_status = case_when(
      ogttFasting >7.0 ~ "Yes",TRUE ~ "No"
    )
  )

ogtt_no_overt <-gdm_ogtt_results %>% filter(overt_status == "No")

#1. Generate the OGTT population based data
patientIDs<- ogtt_no_overt %>% select(PatientID) %>% distinct()

ogtt_full_data <-gdm_data %>% filter(PatientID %in% patientIDs$PatientID)

##Demographic Data

demographic_data <- ogtt_full_data %>%
  select(PatientID,Location_MisLocID,Birthdate,Name...9,Name...10,
         EducationLevel,SocialEducationLevel,MaritalStatus,OccupationalStatus) %>% 
  rename(Religion = Name...10, Ethnicity = Name...9) %>%
  group_by(PatientID) %>%
  summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))

    

Vitals_data<-ogtt_full_data %>% select(PatientID,ServiceDateTime,BMI, BMIClass, BSA, Height, Weight,BP,Temperature,Pulse,DateLastMenstrualPeriod)%>%
  group_by(PatientID) %>%
  arrange(is.na(ServiceDateTime), ServiceDateTime, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()

Medical_history <-ogtt_full_data %>% select(PatientID,ServiceDateTime,Diabetes...11,Diabetes...64,FamDiabetes,FamHypertension,
                                            PARA,Hypertension...12,Hypertension...65,Gravida,StillBirth,BirthControlMethod,OnBirthControlAtConception,CurrentlyPregnant,TermPregnancy)%>%
                                                group_by(PatientID) %>%
                                          summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))
Lifestyle_data <- ogtt_full_data %>%
  select(PatientID,SmokingStatus,DrugUse,AlcoholType,AlcoholFrequency,CaffeineIntake) %>% 
  group_by(PatientID) %>%
  summarise(across(everything(), ~ dplyr::first(.[!is.na(.)]), .names = "{.col}"))

Lab_data<-ogtt_full_data %>% select(PatientID,ServiceDateTime,HemoglobinA1C,HemoglobinA1C_IFCC,TriiodothyronineT3Free,FreeT4,TSH,Iron)%>%
  group_by(PatientID) %>%
  arrange(is.na(ServiceDateTime), ServiceDateTime, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()

#pregnancy_details<-gdm_ogtt_results_full_data %>% select(PatientID,ServiceDateTime,MenstrualHistory,FirstEverPregnancy,
 #                                                               ANTA_ANC,ANTA_AP,ANTA_AU,ANTA_B,ANTA_DA,ANTA_DP,ANTA_DR,ANTA_GYN,SABC,OBDATC)



### Data Preparation

Vitals_data <-  Vitals_data %>% mutate(
  Height = str_remove_all(Height, "[{}]"),
  Weight = str_remove_all(Weight, "[{}]")
  ) %>%
  separate(Height, into = c("Height_Part1", "Height_Part2"), sep = "\\|", convert = TRUE) %>%
  separate(Weight, into = c("Weight_Part1", "Weight_Part2"), sep = "\\|", convert = TRUE) %>%
  mutate(height_m = Height_Part1 / 100) %>%
  mutate(Weight_kg = Weight_Part1 / 1000)%>%
  mutate(
    BMICalculated = ifelse(!is.na(Weight_kg) & !is.na(height_m) & height_m > 0,
                           Weight_kg / (height_m^2),
                           NA)
  ) %>% select(-Height_Part1,-Height_Part2,-Weight_Part1,-Weight_Part2,-BMI,-BMIClass)

### NEXT STEPS
#1. Create a unified dataframe with variables with less than 40% missingness
#2. Data imputation - MICE


##Data Exploration
missing_data_plot <- Lab_data %>%  summarise(across(everything(), ~mean(is.na(.)) * 100)) %>%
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
