
#Including necessary libraries

library(tidyverse)  # for data manipulation and visualization
library(readxl)     # for reading Excel files)
library(leaflet)
library(maps)
library(car)
library(pscl)
library(pROC)
library(ResourceSelection)
library(forcats)
library(broom)
library(rcompanion)
library(logistf)
library(officer)
library(flextable)
library(emmeans)

# Importing the data set

joined_data_16_3_26 <- read_csv("data/CLEANED_DATA/joined_data_16.3.26.csv")
names(joined_data_16_3_26)



####################
# 12.11.26 I reorganized the code to ensure it will be as correct as possible- you might consider what to do with the confirmed E.coli or Klebsiella originating from
#from the Salmonella  protocol where the ceftriaxone is below 23, these are ESCR , however do we no for certain that these isolates were the ones tested? might have been a mixed colony on the plate?, On the other hand if the ceftriaxone mm zones are <23 would that not be relevant as a ESCR Salmonella as well?

# Test that we get the controls and cases as intended!

Original_joined_1 <- joined_data_16_3_26 %>%
  select(
    INIKA_ID.x.x,
    CRO_ED30,
    MEM_ED10,
    Isolate_NVI,
    VITEK_MS_Results,
    Isolate,
    PROTOCOL
  ) %>%
  mutate(
    Ceftriaxone = as.numeric(CRO_ED30),
    Meropenem = as.numeric(MEM_ED10)
  ) %>%
  mutate(
    Case = case_when(
      Meropenem < 27 &
        Isolate_NVI %in% c("E. coli") ~ 1, # I have changed here as the K.pneumoniae have different ECOFF value
      Meropenem < 25 &
        Isolate_NVI %in% c("Klebsiella pneumoniae") ~ 1,
      
      Ceftriaxone < 23 &
        VITEK_MS_Results %in% c("Escherichia coli", "Klebsiella pneumoniae") ~ 1,
      
      Isolate == "No growth" ~ 0,
      
      TRUE ~ NA_real_
    )
  ) %>%
  mutate(INIKA_ID = as.character(INIKA_ID.x.x)) %>%
  filter(!is.na(Case)) %>%
  group_by(INIKA_ID) %>%
  slice_max(order_by = Case, n = 1, with_ties = FALSE) %>%
  ungroup()
##########################################
# This was tests performed before we included the last part of the code
duplicated_test<-Original_joined_1$INIKA_ID[duplicated(Original_joined_1$INIKA_ID)]
print(duplicated_test)

#23184 22160 11348 12311
# Tested each duplicate manually to see that there are only cases among them. Still we need to only keep one case for each observation.
Duplicates<-Original_joined_1%>%
  filter(INIKA_ID == "22160")


Test<-Original_joined_1%>%
  distinct(INIKA_ID)
# 628
##############################################
#To ensure we have not filtered out any observations unintended; I do a Check here as well looking at those that are NA

Original_joined_NA <- joined_data_16_3_26 %>%
  select(
    INIKA_ID.x.x,
    CRO_ED30,
    MEM_ED10,
    Isolate_NVI,
    VITEK_MS_Results,
    Isolate,
    PROTOCOL
  ) %>%
  mutate(
    Ceftriaxone = as.numeric(CRO_ED30),
    Meropenem = as.numeric(MEM_ED10)
  ) %>%
  mutate(
    Case = case_when(
      Meropenem < 27 &
        Isolate_NVI %in% c("E. coli") ~ 1, # I have changed here as per line 51 above
      Meropenem < 25 &
        Isolate_NVI %in% c("Klebsiella pneumoniae") ~ 1,
      
      Ceftriaxone < 23 &
        VITEK_MS_Results %in% c("Escherichia coli", "Klebsiella pneumoniae") ~ 1,
      
      Isolate == "No growth" ~ 0,
      
      TRUE ~ NA_real_
    )
  ) %>%
  mutate(INIKA_ID = as.character(INIKA_ID.x.x)) %>%
  filter(is.na(Case))

# Seems fine- But Maulid take a look you too, These are the ones that will be excluded from the riskfactor analyses!

###############################################
Original_joined <- joined_data_16_3_26 %>%
  mutate(
    Ceftriaxone = as.numeric(CRO_ED30),
    Meropenem = as.numeric(MEM_ED10)
  ) %>%
  mutate(
    Case = case_when(
      Meropenem < 27 &
        Isolate_NVI %in% c("E. coli") ~ 1,
      Meropenem < 25 &
        Isolate_NVI %in% c("Klebsiella pneumoniae") ~ 1,

      Ceftriaxone < 23 &
        VITEK_MS_Results %in% c("Escherichia coli", "Klebsiella pneumoniae") ~ 1,

      Isolate == "No growth" ~ 0,

      TRUE ~ NA_real_
    )
  ) %>%
  mutate(INIKA_ID = as.character(INIKA_ID.x.x)) %>%
  filter(!is.na(Case)) %>%
  group_by(INIKA_ID) %>%
  slice_max(order_by = Case, n = 1, with_ties = FALSE) %>%
  ungroup()%>%

# Create numeric Outcome (1 = Positive, 0 = Negative) for the regression
 # mutate(Case = as.numeric(Case)) %>% This is already done can be removed
  
  
  # Select and Rename columns
  select(INIKA_ID,
         Ceftriaxone,
    Case,
    GENDER,
    REGION = REGION.x,
    SEASON = SEASON.x,
    DISTRICT = DISTRICT.x,
    Age_yrs,
    participant_category  = ORIGIN_OF_SAMPLE.x,
    Prior_awareness_of_AMR = "Have you ever heard about AMR?",
    Ever_used_antibiotics = "Have you or your children used any antibiotics at any time?",                                        
    Used_Antibiotics_Past_6_months = "Have you or your children used any antibiotics in the past six months?",
    Prescription_After_Lab_results = "If was prescribed by the prescriber, was it after Laboratory results of culture and sensitivity?",
    Owns_farm_animals = "Do you have farm animals at your home place?",
    Owns_Poultry_farm = "Do you have a poultry farm at your home?", 
    Animals_Treated = "Are your animals being treated for any diseases?",
    Caretaking_Animals = "Do you participate in taking care of Poultry i.e. Cleaning/Feeding?",  
    Withdrawal_Time = "If Yes, does the veterinary doctor tell you about the withdrawal time?",
    Household_toilet_availability = "Do you have a toilet at your home place?",
    Wash_hands_after_toilet_visit = "Do you wash your hands with soap after every toilet visit?",
    OccupationalStatus = "What is your occupation and/or of your caretaker?*"
  ) %>%
  # Rename Ilemala to Ilemela before changing to factor
  mutate(DISTRICT = ifelse(DISTRICT == "Ilemala", "Ilemela", as.character(DISTRICT))) %>%
  
  # Recode OccupationalStatus into 4 major publication subgroups
  mutate(
    OccupationalStatus = str_trim(as.character(OccupationalStatus)), # Clean trailing/leading spaces
    OccupationalStatus = case_when(
      OccupationalStatus %in% c(
        "Bank Menager", "Clerk", "Construction engineer","Construction technician",
        "Electrical engineering","Engineer", 
        "Guard", "Laboratory technologist", "Mechanical engineering", 
        "Medical clinical officer", "Medical doctor", "Nurse", "Police", 
        "Soldier", "Tanesco worker", "Teacher", "Village executive officer"
      ) ~ "Formal employment",
      
      OccupationalStatus %in% c(
        "Barber", "Business man", "Business Man", "Business woman", "Business", 
        "Carpenter", "Entrepreneur", "Food vendor", "Local construction technician", 
        "Plumber", "Tailor", "Traditional healer"
      ) ~ "Informal/Self employment",
      
      OccupationalStatus %in% c(
        "Animal husbandry", "Carter", "Driver", "Fisherman", 
        "Motorcycle rider", "Peasant"
      ) ~ "Agriculture and Transportation",
      
      OccupationalStatus %in% c("Student", "Priest") ~ "Others",
      
      TRUE ~ as.character(OccupationalStatus) # Catch-all for missing or unmapped values
    )
  ) %>%
  
  # Convert to factors to ensure levels display sequentially
  mutate(across(-Case, ~as.factor(.x))) %>%
  
  # Create factor versions and derived demographic/age categories
  mutate(
    Outcome_Factor = factor(
      Case,
      levels = c(1, 0),
      labels = c("ESCR Positive", "Negative")
    ),
    Demographic = case_when(
      DISTRICT %in% c("Magu", "Hai", "Moshi Rural") ~ "Rural",
      TRUE ~ "Urban"
    ),
    Age_yrs = as.numeric(as.character(Age_yrs)),
    Age_group = case_when(
      Age_yrs < 13 ~ "Children",
      Age_yrs >= 13 & Age_yrs < 20 ~ "Teens",
      Age_yrs >= 20 & Age_yrs < 30 ~ "Young Adults",
      Age_yrs >= 30 & Age_yrs < 45 ~ "Adults",
      Age_yrs >= 45 & Age_yrs < 60 ~ "Middle Age",
      Age_yrs >= 60 ~ "Old",
      TRUE ~ "Check"
    ),
    Age_group = factor(
      Age_group, 
      levels = c("Children", "Teens", "Young Adults", "Adults", "Middle Age", "Old", "Check")
    )
  )
View(Original_joined)


# 1.How many observations of cases and controls in total?
# 2.How many observations of cases and controls in per district?
# 3.How many observations of cases and controls in per district and origin category?

#1 
data<-Original_joined%>%
 count(Case)

#215  cases, 413 controls

#2
 data<-Original_joined%>%
   group_by(DISTRICT)%>%
   summarise(
     n_Cases=sum(Case==1, na.rm= TRUE),
     n_controls=sum(Case==0, na.rm= TRUE),
     total=n(),
     .groups="drop"
   )
 
 data_Origin_district<-Original_joined%>%
   group_by(DISTRICT, participant_category)%>%
   summarise(
     n_Cases=sum(Case==1, na.rm= TRUE),
     n_controls=sum(Case==0, na.rm= TRUE),
     total=n(),
     .groups="drop"
   )%>%
   arrange(DISTRICT, participant_category)


# 20.06.26 Note the age_groups gives to small groups and are so correlated with the origin of the samples so we will omit the age from any further analyses- see script "aldersfordeling_script.R"
# So it is fine to exclude Age_group from the vars, I think! Or it has to be grouped in another way! 

# Before doing anything get the frequencies of the answers from all the Independent variables


vars <- c("GENDER","REGION","SEASON",
          "DISTRICT",
          "Age_group", "participant_category","Prior_awareness_of_AMR", "Ever_used_antibiotics", "Used_Antibiotics_Past_6_months",
          "Prescription_After_Lab_results","Owns_farm_animals","Owns_Poultry_farm","Animals_Treated",
          "Caretaking_Animals","Withdrawal_Time","Household_toilet_availability","Wash_hands_after_toilet_visit", 
          "Demographic", "OccupationalStatus"
)

result <- lapply(vars, function(v) {
  Original_joined %>%
    mutate(
      var = .data[[v]],
      var = ifelse(is.na(var), "NA", as.character(var)),
      Case = ifelse(is.na(Case), "NA", as.character(Case))
    ) %>%
    count(variable = v, value = var, Case)
}) %>%
  bind_rows()

result
################################################################################
# Table 1. Frequencies in %
# Clean the data set by filtering out "Missing" entries for either controls or cases
data_model_clean <- Original_joined %>%  
  filter(
    Used_Antibiotics_Past_6_months != "Missing",
    Owns_farm_animals != "Missing",
    Owns_Poultry_farm != "Missing",
    Ever_used_antibiotics != "Unsure",  
    Used_Antibiotics_Past_6_months  != "Unsure" 
  )

# Define the variables for frequency calculation
vars <- c("GENDER","REGION","SEASON",
          "DISTRICT",
          "Age_group", "participant_category","Prior_awareness_of_AMR", "Ever_used_antibiotics", "Used_Antibiotics_Past_6_months",
          "Prescription_After_Lab_results","Owns_farm_animals","Owns_Poultry_farm","Animals_Treated",
          "Caretaking_Animals","Withdrawal_Time","Household_toilet_availability","Wash_hands_after_toilet_visit", 
          "Demographic", "OccupationalStatus")

# Compute the frequencies using the newly cleaned data (data_model_clean)
result <- lapply(vars, function(v) {
  data_model_clean %>%  
    mutate(
      var = .data[[v]],
      var = ifelse(is.na(var), "NA", as.character(var)),
      Case = ifelse(is.na(Case), "NA", as.character(Case))
    ) %>%
    count(variable = v, value = var, Case)
}) %>%
  bind_rows()

# 529 observations when cleaned!

#Check again how it is distributed amiong the cases and controls

# 1.How many observations of cases and controls in total?
# 2.How many observations of cases and controls in per district?
# 3.How many observations of cases and controls in per district and origin category?

#1 
data<-data_model_clean%>%
  count(Case)

#189 cases, 340 controls

#2
data<-data_model_clean%>%
  group_by(DISTRICT)%>%
  summarise(
    n_Cases=sum(Case==1, na.rm= TRUE),
    n_controls=sum(Case==0, na.rm= TRUE),
    total=n(),
    .groups="drop"
  )

data_Origin_district<-data_model_clean%>%
  group_by(DISTRICT, participant_category)%>%
  summarise(
    n_Cases=sum(Case==1, na.rm= TRUE),
    n_controls=sum(Case==0, na.rm= TRUE),
    total=n(),
    .groups="drop"
  )%>%
  arrange(DISTRICT, participant_category)




# Re-code 0/1 to Control/Case, pivot wider, and calculate percentages
table_ready <- result %>%
  mutate(Case = case_when(
    Case == "0" ~ "Control",
    Case == "1" ~ "Case",
    TRUE        ~ as.character(Case) # Keeps "NA" or any other value intact
  )) %>%
  pivot_wider(
    names_from = Case, 
    values_from = n, 
    values_fill = 0
  ) %>%
  # Ensure both Control and Case columns exist even if data is thin
  { if(!"Control" %in% names(.)) mutate(., Control = 0) else . } %>%
  { if(!"Case" %in% names(.)) mutate(., Case = 0) else . } %>%
  # Group by Variable to calculate percentages within each specific factor
  group_by(variable) %>%
  mutate(
    Control_Pct = (Control / sum(Control)) * 100,
    Case_Pct    = (Case / sum(Case)) * 100
  ) %>%
  ungroup() %>%
  mutate(Total = Control + Case) %>%
  rename(Variable = variable, Stratum = value) %>%
  
  # CUSTOM SORTING: Kilimanjaro districts first (Hai, Moshi Rural, Moshi Urban), then Mwanza (Ilemela, Magu, Nyamagana) 
  mutate(
    row_id = row_number(),
    dist_group = case_when(
      Variable == "DISTRICT" & Stratum %in% c("Hai", "Moshi Rural", "Moshi Urban") ~ 1,
      Variable == "DISTRICT" & Stratum %in% c("Ilemela", "Magu", "Nyamagana") ~ 2,
      Variable == "DISTRICT" ~ 3,
      TRUE ~ 0
    )
  ) %>%
  mutate(Variable = factor(Variable, levels = vars)) %>%
  arrange(Variable, dist_group, if_else(Variable == "DISTRICT", Stratum, as.character(row_id))) %>%
  select(-row_id, -dist_group) %>%

# Format the text to combine counts and percentages 
mutate(
  Control_fmt = sprintf("%s (%.1f%%)", format(Control, big.mark = ","), Control_Pct),
  Case_fmt    = sprintf("%s (%.1f%%)", format(Case, big.mark = ","), Case_Pct)
) %>%
  # Rearrange for final display
  select(Variable, Stratum, Case_fmt, Control_fmt, Total)


# Create a professional, publishable Word Table 
ft <- flextable(table_ready) %>%
  # Set professional column headers
  set_header_labels(
    Variable = "Variable",
    Stratum = "Stratum",
    Case_fmt = "Case (N, %)",
    Control_fmt = "Control (N, %)",
    Total = "Total (N)"
  ) %>%
  # Merge variable name rows vertically for clean presentation
  merge_v(j = ~ Variable) %>%  
  # Apply formal academic theme (black/grey lines, clean layout)
  theme_vanilla() %>%
  # Formatting headers and fonts
  bold(part = "header") %>%
  color(color = "#1F4E78", part = "header") %>% # Deep Navy professional header text
  font(fontname = "Calibri", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  # Set alignment (Left-align labels, Right-align metrics)
  align(j = c("Variable", "Stratum"), align = "left", part = "all") %>%
  align(j = c("Case_fmt", "Control_fmt", "Total"), align = "right", part = "all") %>%
  # Add thousands separators for the raw Total column
  colformat_int(j = "Total", big.mark = ",") %>%
  # Autofit column widths safely
  autofit()

# Initialize Word Document and export to Results folder
dir.create("Results", showWarnings = FALSE) # Ensures folder exists

doc <- read_docx() %>%
  body_add_par("Statistical Analysis Report: Case-Control Crosstabulation", style = "heading 1") %>%
  body_add_par("Generated automatically from consolidated R workspace metrics.", style = "Normal") %>%
  body_add_par("", style = "Normal") %>%  
  body_add_flextable(ft) %>%
  body_add_par("Note: Missing values were treated as explicit 'NA' components. 
  Rows were omitted if 'Used_Antibiotics_Past_6_months', 'Owns_farm_animals' and 'Owns_Poultry_farm' data was recorded as 'Missing'. 
               And 'Used_Antibiotics_Past_6_months' or 'Ever_used_antibiotics' data was recorded as 'Unsure'. 
               Percentages reflect proportions within column totals per variable.", style = "Table Caption")

# Save file
print(doc, target = "Results/Frequencies_Percent_of_respondents_17.07.26.docx")
################################################################################

# =========================================================================
# Supplementary Table S1: Univariate Logistic Regression Models
# =========================================================================

# Define all variables to include
all_vars <- c(
  "GENDER",
  "REGION",
  "DISTRICT",
  "Demographic",
  "SEASON",
  "Age_group",
  "participant_category",
  "Prior_awareness_of_AMR",
  "Ever_used_antibiotics",
  "Used_Antibiotics_Past_6_months",
  "Owns_farm_animals",
  "Owns_Poultry_farm",
  "Household_toilet_availability",
  "Wash_hands_after_toilet_visit",
  "OccupationalStatus"
)

# Reorder variables as requested: Origin of Sample, Region, Season, District, Gender, then the rest
priority_vars <- c("participant_category", "REGION", "SEASON", "DISTRICT", "GENDER", "Age_group","Demographic","OccupationalStatus")
remaining_vars <- setdiff(all_vars, priority_vars)
vars <- c(priority_vars, sort(remaining_vars))

# Prepare data, handle NA cases, and map Executive officer directly into "Others" as there is only one case with no control
data_model <- data_model_clean %>%
  filter(!is.na(Case), Case != "NA", Case != "") %>%
  mutate(
    # Strictly map Case to numeric 0 and 1
    Case = case_when(
      Case == 1 | Case == "1" | Case == "Case" ~ 1,
      Case == 0 | Case == "0" | Case == "Control" ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(Case)) %>% 
  mutate(
    # Convert predictor variables from numeric placeholders to text labels
    across(all_of(vars), ~ {
      char_var <- as.character(.x)
      mapped_var <- case_match(char_var,
                               "1" ~ "No",
                               "2" ~ "Yes",
                               "3" ~ "Unsure",
                               .default = char_var
      )
      mapped_var
    }),
    
    # GROUPING: Recode "Executive officer" (and variations) directly into "Others" 
    # so they combine with the existing "Others" category.
    OccupationalStatus = case_when(
      str_detect(OccupationalStatus, regex("Executive officer", ignore_case = TRUE)) ~ "Others",
      OccupationalStatus == "Other / Professional" ~ "Others",
      TRUE ~ OccupationalStatus
    ),
    
    # Convert all variables to factors
    across(all_of(vars), as.factor)
  )

# Function to run model, extract 95% CI, and include baseline reference levels
run_univ <- function(var) {
  formula <- as.formula(paste("Case ~", var))
  model <- glm(formula, data = data_model, family = binomial)
  
  ref_level <- levels(data_model[[var]])[1]
  
  ref_row <- tibble(
    Variable = var,
    term = paste0(var, ref_level),
    estimate = 0,
    OR = 1,
    Lower_CI = 1,
    Upper_CI = 1,
    p.value = NA_real_
  )
  
  broom::tidy(model, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%   
    mutate(
      Variable = var,
      OR = exp(estimate),
      Lower_CI = exp(conf.low),         
      Upper_CI = exp(conf.high)         
    ) %>%
    select(Variable, term, estimate, OR, Lower_CI, Upper_CI, p.value) %>%
    bind_rows(ref_row, .)  
}

# Run all models
univ_results <- lapply(vars, run_univ) %>%
  bind_rows()

# Clean up term labels for presentation
univ_results <- univ_results %>%
  mutate(
    term = mapply(function(v, t) gsub(paste0("^", v), "", t), Variable, term)
  )

# Format table data and apply custom district ordering (Kilimanjaro first, then Mwanza)
table_ready <- univ_results %>%
  rename(Term = term) %>%
  mutate(
    dist_group = case_when(
      Variable == "DISTRICT" & Term %in% c("Hai", "Moshi Rural", "Moshi Urban") ~ 1,
      Variable == "DISTRICT" & Term %in% c("Ilemela", "Magu", "Nyamagana") ~ 2,
      Variable == "DISTRICT" ~ 3,
      TRUE ~ 0
    ),
    row_id = row_number()
  ) %>%
  # Enforce the custom variable display order
  mutate(Variable = factor(Variable, levels = vars)) %>%
  arrange(Variable, dist_group, if_else(Variable == "DISTRICT", Term, as.character(row_id))) %>%
  select(-row_id, -dist_group) %>%
  mutate(
    star = case_when(
      is.na(p.value)   ~ "",
      p.value < 0.001  ~ "***†",
      p.value < 0.01   ~ "**†",
      p.value < 0.05   ~ "*†",
      round(p.value, 3) == 0.050 ~ "*†",
      p.value < 0.20   ~ "*†",
      TRUE             ~ ""
    ),
    OR_CI = ifelse(OR == 1 & is.na(p.value), 
                   "1.00", 
                   sprintf("%.2f [%.2f - %.2f]", OR, Lower_CI, Upper_CI)),
    p_fmt = case_when(
      is.na(p.value)   ~ "—",
      p.value < 0.001  ~ paste0("<0.001", star),
      TRUE             ~ sprintf("%.3f%s", p.value, star)
    ),
    estimate_fmt = ifelse(is.na(p.value), "0.000", sprintf("%.3f", estimate))
  ) %>%
  select(Variable, Term, estimate_fmt, OR_CI, p_fmt, p.value)

# Create a professional Word Table (Flextable)
ft_regression <- flextable(table_ready) %>%
  merge_v(j = ~ Variable) %>%
  theme_vanilla() %>%
  set_header_labels(
    Variable = "Variable",
    Term = "Term / Group Level",
    estimate_fmt = "Log-Odds Estimate",
    OR_CI = "Odds Ratio [95% CI]",
    p_fmt = "p-value"
  ) %>%
  bold(part = "header") %>%
  color(color = "#1F4E78", part = "header") %>% 
  font(fontname = "Calibri", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  align(j = c("Variable", "Term"), align = "left", part = "all") %>%
  align(j = c("estimate_fmt", "OR_CI", "p_fmt"), align = "right", part = "all") %>%
  void(j = ~ p.value, part = "all") %>%
  autofit()

# Initialize Word Document and export to Results folder
dir.create("Results", showWarnings = FALSE)

doc_regression <- read_docx() %>%
  body_add_par("Statistical Analysis Report: Univariate Logistic Regression Models", style = "heading 1") %>%
  body_add_par("Generated automatically from consolidated R workspace metrics.", style = "Normal") %>%
  body_add_par("", style = "Normal") %>%  
  body_add_flextable(ft_regression) %>%
  body_add_par("Note: First level listed for each variable (OR = 1.00) represents the baseline reference group. Significance tiers: *p < 0.05, **p < 0.01, ***p < 0.001. † Screened for multivariable model inclusion (p < 0.20).", style = "Table Caption")

# Save file 
print(doc_regression, target = "Results/Univariate_regression_results_17.07.26.docx")
################################################################################
#Check for dependencies before doing the multivariate analyses
# Conditional variables not included_ because they are clearly not independent and the have also many missing informations, "Withdrawal_Time","Prescription_After_Lab","Animals_Treated","Caretaking_Animals",

vars <- c(
  "GENDER","REGION","participant_category","DISTRICT", "Demographic", "SEASON", "Age_group",
  "Prior_awareness_of_AMR","Ever_used_antibiotics","Used_Antibiotics_Past_6_months","Owns_farm_animals","Owns_Poultry_farm",
  "Household_toilet_availability","Wash_hands_after_toilet_visit","OccupationalStatus" 
)
check_assoc <- function(v1, v2) {
  tab <- table(data_model[[v1]], data_model[[v2]])
  
  test <- chisq.test(tab, simulate.p.value = TRUE, B = 2000)
  cv <- cramerV(tab)
  
  data.frame(
    Var1 = v1,
    Var2 = v2,
    p_value = test$p.value,
    Cramers_V = cv
  )
}

# all pairwise combinations
pairs <- combn(vars, 2, simplify = FALSE)

assoc_results <- lapply(pairs, function(x) check_assoc(x[1], x[2])) %>%
  bind_rows()

assoc_results 

################################################################################
## Supplementary Table S2
# Pairwise Chi-Squared Tests & Cramer's V Strength of Association
# Ensure the output directory exists
if(!dir.exists("Results")) dir.create("Results")

#  Format the data frame for manuscript presentation
table_data <- assoc_results %>%
  mutate(
    # Determine association strength stars based on significance and effect size
    star = case_when(
      p_value < 0.05 & Cramers_V >= 0.30 ~ "***", # Strong
      p_value < 0.05 & Cramers_V >= 0.10 ~ "**",  # Moderate
      p_value < 0.05                     ~ "*",   # Weak
      TRUE                               ~ ""     # Not Significant
    ),
    # Merge Cramer's V and its significance star into a single column
    Cramers_V_fmt = sprintf("%.3f%s", Cramers_V, star),
    
    # Standardize p-values to 3 decimal places per standard journal guidelines
    p_value_fmt = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value))
  ) %>%
  select(Var1, Var2, p_value_fmt, Cramers_V_fmt)

#  Build a high-quality, APA-style manuscript table
ft <- flextable(table_data) %>%
  set_header_labels(
    Var1 = "Variable 1",
    Var2 = "Variable 2",
    p_value_fmt = "p-value",
    Cramers_V_fmt = "Cramer's V"
  ) %>%
  theme_booktabs() %>% # Clean horizontal lines, no vertical lines
  font(fontname = "Calibri", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  align(j = c("Var1", "Var2"), align = "left", part = "all") %>%
  align(j = c("p_value_fmt", "Cramers_V_fmt"), align = "right", part = "all") %>%
  padding(padding.top = 4, padding.bottom = 4, 
          padding.left = 6, padding.right = 6, part = "all") %>%
  color(color = "#333333", part = "header") %>%
  bold(part = "header") %>%
  autofit()

# Define text properties for document headers
title_style    <- fp_text(font.size = 18, bold = TRUE, color = "#1F4E78", font.family = "Calibri")
subtitle_style <- fp_text(font.size = 11, italic = TRUE, color = "#595959", font.family = "Calibri")

#  Initialize and construct the Word Document
doc <- read_docx() %>%
  body_add_fpar(fpar(ftext("Statistical Association Analysis Report", prop = title_style))) %>%
  body_add_fpar(fpar(ftext("Pairwise Chi-Squared Tests & Cramer's V Strength of Association", prop = subtitle_style))) %>%
  body_add_par("", style = "Normal") %>% 
  
  body_add_par("1. Methodology & Overview", style = "heading 2") %>%
  body_add_par(
    "This document summarizes the pairwise associations evaluated across the categorical variables. Pearson's Chi-Squared test of independence was performed using Monte Carlo simulated p-values (B = 2,000 simulations) to correct for cell dispersion issues and structural sparsity. Cramer's V metrics measure the strength of relationship effect size.",
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal") %>% 
  
  body_add_par("2. Pairwise Association Table", style = "heading 2") %>%
  body_add_par("Table 1: Matrix of pairwise associations, significance scores, and descriptive effect sizes.", style = "Table Caption") %>%
  body_add_flextable(ft) %>%
  body_add_par("", style = "Normal") %>% 
  body_add_par(
    "Note: Association strength tiers are indicated via Cramer's V coefficients using asterisks based on statistical significance (p < 0.05): 
    * = Weak relationship (Cramer's V < 0.10), 
    ** = Moderate relationship (Cramer's V 0.10 to < 0.30), and 
    *** = Strong relationship (Cramer's V ≥ 0.30).", 
    style = "Table Caption"
  )

# Printing out  a csv file as well:
write.csv(table_data,"Results/Pairwise_Cramers.csv")

# Save the document
print(doc, target = "Results/Pairwise Chi-Squared Tests & Cramer's V Strength of Association_17.07.26.docx")
################################################################################

# SELECT VARIABLES (p < 0.20) 
vars_selected <- univ_results %>%
  filter(p.value < 0.20) %>%
  pull(Variable) %>%
  unique()

vars_selected

# CHOOSE ONE VARIABLE AT THE TIME.

model_Mv1 <- glm(Case ~ DISTRICT + SEASON,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv1), confint(model_Mv1)))

summary(model_Mv1)


model_Mv1.1 <- glm(Case ~ SEASON + Demographic, 
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv1.1), confint(model_Mv1.1)))

summary(model_Mv1.1)

#(! Note it is not possible to include both demographic and District seem district is a better predictor than the demographic!)



model_Mv2 <- glm(Case ~ DISTRICT + SEASON + participant_category,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv2), confint(model_Mv2)))
summary(model_Mv2)

#AIC= 634.14

model_Mv3 <- glm(Case ~ DISTRICT+ SEASON + participant_category + Prior_awareness_of_AMR,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv3), confint(model_Mv3)))

summary(model_Mv3)
#AIC 631.68 ( slightly improvement than Mv2)
vif(model_Mv3)


model_Mv4 <- glm(Case ~ DISTRICT + SEASON + participant_category + Age_group + Prior_awareness_of_AMR,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv4), confint(model_Mv4)))

summary(model_Mv4)
#AIC 632,49  Not better at all! 

model_Mv5 <- glm(Case ~ DISTRICT + SEASON + participant_category + Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv5), confint(model_Mv5)))

summary(model_Mv5)

vif(model_Mv5)


hoslem.test(model_Mv5$y, fitted(model_Mv5), g = 10)


pR2(model_Mv5)


#AIC: 629,85 Better than Mv3, But used ab last six month are just above the significance of 0.05

model_Mv5.2 <- glm(Case ~ DISTRICT + SEASON + participant_category + Prior_awareness_of_AMR + Household_toilet_availability,
                   data = data_model,
                   family = binomial)

exp(cbind(OR = coef(model_Mv5.2), confint(model_Mv5.2)))

summary(model_Mv5.2)

#AIC: 628,86  Better than Mv5



# Had to correct the model_Mv6 from Mv5 in the code below! was wrong written!

model_Mv6 <- glm(Case ~ DISTRICT + SEASON + participant_category + Household_toilet_availability+ Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv6), confint(model_Mv6)))

summary(model_Mv6)
vif(model_Mv6)

#AIC 626,92 Note this is better (lower than Mv5.2) and suddenly the Heard_AMR are below 0.05

# Interaction term
model_Mv6.2 <- glm(Case ~ DISTRICT * participant_category+ 
                 SEASON + Household_toilet_availability+ Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv6.2), confint(model_Mv6.2)))

summary(model_Mv6.2)

hoslem.test(model_Mv6.2$y, fitted(model_Mv6.2), g = 10)


pR2(model_Mv6.2)

#AIC 628,11 Note the model is not better, as this is higher on the other hand one of the interaction terms ( Ilemala*Origin of sample are significant which then are tempting to include....)

#I got some help from AI
#It wants us to make a model for all the other variable except DISTRICT and ORIGIN- Model_A
#It wants us to make a Model for all the other variable and DISTRICT + ORIGIN - model_Mv6
#It wants us to make a Model for all the other variable and DISTRICT * ORIGIN - Model_C ( now model 6.2) interaction

model_A<- glm(Case ~ SEASON + Household_toilet_availability+ Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
               data = data_model,
               family = binomial)

exp(cbind(OR = coef(model_A), confint(model_A)))

summary(model_A)
# 634,57

model_Mv6 <- glm(Case ~ DISTRICT + participant_category+ 
                 SEASON + Household_toilet_availability+ Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
               data = data_model,
               family = binomial)

exp(cbind(OR = coef(model_Mv6), confint(model_Mv6)))

summary(model_Mv6)
#AIC: 626,93

hoslem.test(model_Mv6$y, fitted(model_Mv6), g = 10)


pR2(model_Mv6)
# Model_Mv6 seems to be the best model! )

model_C <- glm(Case ~ DISTRICT * participant_category+ 
                     SEASON + Household_toilet_availability+ Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
                   data = data_model,
                   family = binomial)

exp(cbind(OR = coef(model_C), confint(model_C)))

summary(model_C)

hoslem.test(model_C$y, fitted(model_C), g = 10)


pR2(model_C)

#AIC 628,11

# Likelihood ratio test
anova(model_A,model_Mv6,model_C, test= "Chisq")
#( Model B significant)
#Compare AIC
AIC(model_A,model_Mv5,model_Mv6)


emm<-emmeans(model_C,
             ~participant_category|DISTRICT, 
             type="response")
emm

pairs(emm)



hoslem.test(model_Mv6$y, fitted(model_Mv6), g = 10)


pR2(model_Mv6)

#ORIGIN_OF_SAMPLE- no more significant need to check without
model_Mv7 <- glm(Case ~ DISTRICT + SEASON  + Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months + Household_toilet_availability,
                 data = data_model,
                 family = binomial)

exp(cbind(OR = coef(model_Mv7), confint(model_Mv7)))

summary(model_Mv7)
vif(model_Mv7)


hoslem.test(model_Mv7$y, fitted(model_Mv7), g = 10)


pR2(model_Mv7)


# model_Mv7 seems to be the best since it has lowest AIC (628,46) compared to other models

AIC(model_Mv7,model_A,model_Mv6,model_C)
    

prob <- predict(model_Mv7, type = "response")
roc_curve <- roc(data_model$Case, prob)

auc(roc_curve)

roc1 <- roc(data_model$Case, predict(model_A, type="response"))
roc2 <- roc(data_model$Case, predict(model_Mv7, type="response"))
roc3 <- roc(data_model$Case, predict(model_C, type="response"))
roc4 <- roc(data_model$Case, predict(model_Mv6, type="response"))

roc5 <- roc(data_model$Case, predict(model_Mv5, type="response"))


auc(roc1)
auc(roc2)
auc(roc3)
auc(roc4)
auc(roc5)

# Predicted probabilities
pred_prob <- predict(model_Mv5, type = "response")

# Convert to predicted class using 0.5 cutoff
pred_class <- ifelse(pred_prob > 0.5, 1, 0)

# Confusion matrix
table(Predicted = pred_class,
      Observed = data_model$Case)

cm <- table(Predicted = pred_class,
            Observed = data_model$Case)

TN <- cm[1,1]
FN <- cm[1,2]
FP <- cm[2,1]
TP <- cm[2,2]

accuracy <- (TP + TN) / sum(cm)
sensitivity <- TP / (TP + FN)
specificity <- TN / (TN + FP)

accuracy
sensitivity
specificity
###################################

data_model %>%
  count(Household_toilet_availability) %>%
  mutate(
    Percent = round(100 * n / sum(n), 1)
  )

prop.table(
  table(data_model$Household_toilet_availability, data_model$Case),
  margin = 1
) * 100

####################################################
#Need to do some more tests
# Likelihood ratio test
anova(model_A,model_Mv7, test= "Chisq")
anova(model_A,model_Mv6, model_C,model_Mv7, test= "Chisq")
anova(model_A,model_Mv5,model_Mv6, model_C,model_Mv7, test= "Chisq") # Has been added
# model_Mv6 is significant P=0.003192 # Model_Mv6 is no longer best than Model_Mv5
#Compare AIC
AIC(model_A,model_Mv7,model_C, model_Mv6, model_Mv5 ) # Model_Mv5 has added

# model_Mv6 best AIC

#Odds ratio and 95% CI
exp(cbind(OR=coef(model_A), confint(model_A)))
exp(cbind(OR=coef(model_Mv7), confint(model_Mv7)))
exp(cbind(OR=coef(model_C), confint(model_C)))
exp(cbind(OR=coef(model_Mv6), confint(model_Mv6)))
exp(cbind(OR=coef(model_Mv5), confint(model_Mv5))) # This has been added
################################################################################
# We keep model_Mv5
# Table 2. Multivariable Logistic regression analysis and Fig.1
if(!dir.exists("Results")) { dir.create("Results", showWarnings = FALSE) }

# Define model variables for factor treatment and reference parsing
#DISTRICT + SEASON  + Heard_AMR + Used_AB_SIXM + Has_Toilet
 
#model_vars <- c( "participant_category", "SEASON", "DISTRICT", "Prior_awareness_of_AMR","Used_Antibiotics_Past_6_months", "Household_toilet_availability") 
model_vars <- c( "participant_category", "SEASON", "DISTRICT", "Prior_awareness_of_AMR","Used_Antibiotics_Past_6_months")

# Ensure predictors are factors in the underlying data set to grab reference baselines
data_model <- data_model %>%
  mutate(across(all_of(model_vars), as.factor))

# MODEL DEFINITION & PREDICTIONS 

model_Mv5 <- glm(Case ~ DISTRICT + SEASON + participant_category + Prior_awareness_of_AMR + Used_Antibiotics_Past_6_months , 
                 data = data_model,
                 family = binomial)
# Get AIC  changed to Mv5
prob <- predict(model_Mv5, type = "response")
aic_val <- round(AIC(model_Mv5), 2)

# Predictions & AUC calculation with 95% CI (via pROC)- changed to Mv5
prob <- predict(model_Mv5, type = "response")
roc_curve <- roc(data_model$Case, prob)

auc_val <- round(auc(roc_curve), 3)
auc_ci  <- ci.auc(roc_curve) # Calculates DeLong 95% CI

# Format string for display (e.g., "0.593 (95% CI: 0.548 – 0.638)")
auc_str <- sprintf("%.3f (95%% CI: %.3f – %.3f)", auc_val, auc_ci[1], auc_ci[3])

# Save ROC Plot directly to the Results folder
png("Results/multivariate_roc_curve.png", width = 6, height = 6, units = "in", res = 300)
plot(roc_curve, col = "blue", lwd = 2, main = "ROC Curve")
abline(a = 0, b = 1, lty = 2, col = "gray")
legend("bottomright", legend = paste("AUC =", auc_str), bty = "n", cex = 0.9)
dev.off()


# TIDY RESULTS & EXTRACT METRICS - CHanged to Mv5
multiv_results <- broom::tidy(model_Mv5, exponentiate = FALSE, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    aOR = exp(estimate),
    CI_Lower = exp(conf.low),
    CI_Upper = exp(conf.high)
  ) %>%
  select(term, estimate, std.error, aOR, CI_Lower, CI_Upper, p.value)

# EXPORT RAW TO CSV
write_csv(multiv_results, "Results/Multivariate_analysis_results.csv")


# GENERATE BASELINES & RESTRUCTURE MANUSCRIPT DATA 
# Construct reference baseline rows dynamically for each covariate factor

reference_rows <- lapply(model_vars, function(v) {
  ref_level <- levels(data_model[[v]])[1]
  tibble(
    Variable = case_when(
      v == "Prior_awareness_of_AMR" ~ "Prior awareness of AMR",
      v == "participant_category" ~ "Participant category",
      v == "DISTRICT" ~ "District",
      v == "SEASON" ~ "Season",
      v == "Used_Antibiotics_Past_6_months" ~ "Used Antibiotics (Past 6 months)",
      
      TRUE ~ v
    ),
    `Term/Level` = as.character(ref_level),
    `Log Odds` = "0.000",
    `Adjusted OR (95% CI)` = "1.00",
    `p-value` = "—"
  )
}) %>% bind_rows()

# Clean and transform model estimates
table_model_data <- multiv_results %>%
  mutate(
    Variable = case_when(
      grepl("Prior_awareness_of_AMR", term) ~ "Prior awareness of AMR",
      grepl("participant_category", term) ~ "Participant category",
      grepl("DISTRICT", term) ~ "District",
      grepl("SEASON", term) ~ "Season",
      grepl("Used_Antibiotics_Past_6_months", term) ~ "Used Antibiotics (Past 6 months)",
      grepl("Household_toilet_availability", term) ~ "Household toilet availability",
      TRUE ~ term
    ),
    
    # Dynamically strips variable prefixes to leave clean stratum name
    `Term/Level` = term,

    `Term/Level` = gsub("^Prior_awareness_of_AMR|^participant_category|^DISTRICT|^Used_Antibiotics_Past_6_months|^SEASON|^Household_toilet_availability", "", `Term/Level`),
   
    
    # Add significance star notation directly to the p-value column
    star = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01  ~ "**",
      p.value < 0.05  ~ "*",
      TRUE            ~ ""
    ),
    `Adjusted OR (95% CI)` = sprintf("%.2f [%.2f – %.2f]", aOR, CI_Lower, CI_Upper),
    `p-value` = ifelse(p.value < 0.001, paste0("<0.001", star), sprintf("%.3f%s", p.value, star)),
    `Log Odds` = sprintf("%.3f", estimate)
  ) %>%
  select(Variable, `Term/Level`, `Log Odds`, `Adjusted OR (95% CI)`, `p-value`)

# Combine reference baselines and values together, keeping variables grouped
table_ready <- bind_rows(reference_rows, table_model_data) %>%
  arrange(factor(Variable, levels = c("Participant category", "Season", "District",
                                      "Prior awareness of AMR","Used_Antibiotics (Past 6 months)")))

# EXPORT TO PUBLICATION-READY WORD TABLE 
ft <- flextable(table_ready) %>%
  merge_v(j = ~ Variable) %>%     
  valign(j = ~ Variable, valign = "top") %>%
  theme_booktabs() %>%            
  autofit() %>%
  set_caption("Table 2: Multivariable Logistic Regression Model of Positive Case Predictors") %>%
  add_footer_lines(paste0("Note: Model fit using a generalized linear model (binomial family, logit link). ",
                          "Model Fit: AIC = ", aic_val, "; Discrimination: AUC = ", auc_str, ". ",
                          "Significance levels: *p < 0.05, **p < 0.01, ***p < 0.001. First level listed per variable (OR = 1.00) indicates baseline reference group."))

# Save Table Only
doc_table <- read_docx() %>%
  body_add_flextable(ft)

print(doc_table, target = "Results/Multivariate_analysis_table2.docx")


# Save ROC Figure Only 
doc_figure <- read_docx() %>%
  body_add_par("Fig. 1 Receiver Operating Characteristic (ROC) curve of the multivariable predictive model", style = "Normal") %>%
  body_add_img(
    src = "Results/Multivariate_roc_curve.png", 
    width = 5.0,    
    height = 5.0,   
    pos = "after"
  ) %>%
  body_add_par(paste0("Note: The blue solid line represents overall model performance (AUC = ", auc_str, 
                      "). The gray dashed line represents the non-discrimination reference line (AUC = 0.500)."), 
               style = "Normal")

print(doc_figure, target = "Results/ROC_CURVE_figure1.docx")
################################################################################
# =========================================================================
# Table 3: Proportions of 3GCR and CR 
# =========================================================================

Original_joined <- joined_data_16_3_26 %>%
  mutate(
    Ceftriaxone = as.numeric(CRO_ED30),
    Meropenem = as.numeric(MEM_ED10),
    CR = case_when(
      Meropenem < 27 & Isolate_NVI == "E. coli" ~ 1L,
      Meropenem < 25 & Isolate_NVI == "Klebsiella pneumoniae" ~ 1L,
      Isolate == "No growth" ~ 0L,
      TRUE ~ NA_integer_
    ),
    `3GCR` = case_when(
      Ceftriaxone < 23 &
        VITEK_MS_Results %in% c("Escherichia coli", "Klebsiella pneumoniae") ~ 1L,
      Isolate == "No growth" ~ 0L,
      TRUE ~ NA_integer_
    ),
    Case = case_when(
      CR == 1L | `3GCR` == 1L ~ 1L,
      Isolate == "No growth" ~ 0L,
      TRUE ~ NA_integer_
    ),
    INIKA_ID = as.character(INIKA_ID.x.x),
    .dedup_key = if_else(!is.na(INIKA_ID) & INIKA_ID != "", INIKA_ID, paste0("__NA_ROW__", row_number()))
  ) %>%
  filter(!is.na(Case)) %>%
  arrange(.dedup_key, desc(Case), desc(CR), desc(`3GCR`)) %>%
  group_by(.dedup_key) %>%
  slice(1) %>%
  ungroup() %>%
  select(
    INIKA_ID,
    Ceftriaxone, Meropenem, `3GCR`, CR,
    Case,
    GENDER,
    REGION = REGION.x,
    SEASON = SEASON.x,
    DISTRICT = DISTRICT.x,
    Age_yrs,
    participant_category = ORIGIN_OF_SAMPLE.x,
    Prior_awareness_of_AMR = "Have you ever heard about AMR?",
    Ever_used_antibiotics = "Have you or your children used any antibiotics at any time?",
    Used_Antibiotics_Past_6_months = "Have you or your children used any antibiotics in the past six months?",
    Prescription_after_laboratory_results = "If was prescribed by the prescriber, was it after Laboratory results of culture and sensitivity?",
    Owns_farm_animals = "Do you have farm animals at your home place?",
    Owns_Poultry_farm = "Do you have a poultry farm at your home?",
    Animals_Treated = "Are your animals being treated for any diseases?",
    Caretaking_Animals = "Do you participate in taking care of Poultry i.e. Cleaning/Feeding?",
    Withdrawal_Time = "If Yes, does the veterinary doctor tell you about the withdrawal time?",
    Household_toilet_availability = "Do you have a toilet at your home place?",
    Wash_hands_after_toilet_visit = "Do you wash your hands with soap after every toilet visit?",
    OccupationalStatus = "What is your occupation and/or of your caretaker?*"
  ) %>%
  mutate(DISTRICT = ifelse(DISTRICT == "Ilemala", "Ilemela", as.character(DISTRICT))) %>%
  mutate(
    OccupationalStatus = str_trim(as.character(OccupationalStatus)),
    OccupationalStatus = case_when(
      OccupationalStatus %in% c(
        "Bank Menager", "Clerk", "Construction engineer", "Construction technician",
        "Electrical engineering", "Engineer",
        "Guard", "Laboratory technologist", "Mechanical engineering",
        "Medical clinical officer", "Medical doctor", "Nurse", "Police",
        "Soldier", "Tanesco worker", "Teacher", "Village executive officer"
      ) ~ "Formal employment",
      OccupationalStatus %in% c(
        "Barber", "Business man", "Business Man", "Business woman", "Business",
        "Carpenter", "Entrepreneur", "Food vendor", "Local construction technician",
        "Plumber", "Tailor", "Traditional healer"
      ) ~ "Informal/Self employment",
      OccupationalStatus %in% c(
        "Animal husbandry", "Carter", "Driver", "Fisherman",
        "Motorcycle rider", "Peasant"
      ) ~ "Agriculture and Transportation",
      OccupationalStatus %in% c("Student", "Priest") ~ "Others",
      TRUE ~ as.character(OccupationalStatus)
    )
  ) %>%
  # Keep Case, 3GCR, CR, Ceftriaxone, Meropenem, and Age_yrs numeric; convert categorical columns to factor
  mutate(across(-c(Case, `3GCR`, CR, Ceftriaxone, Meropenem, Age_yrs), ~ as.factor(.x))) %>%
  mutate(
    Outcome_Factor = factor(Case, levels = c(1, 0), labels = c("ESCR Positive", "Negative")),
    Demographic = case_when(
      DISTRICT %in% c("Magu", "Hai", "Moshi Rural") ~ "Rural",
      TRUE ~ "Urban"
    ),
    Age_yrs = as.numeric(as.character(Age_yrs)),
    Age_group = case_when(
      Age_yrs < 13 ~ "Children",
      Age_yrs >= 13 & Age_yrs < 20 ~ "Teens",
      Age_yrs >= 20 & Age_yrs < 30 ~ "Young Adults",
      Age_yrs >= 30 & Age_yrs < 45 ~ "Adults",
      Age_yrs >= 45 & Age_yrs < 60 ~ "Middle Age",
      Age_yrs >= 60 ~ "Old",
      TRUE ~ "Check"
    ),
    Age_group = factor(
      Age_group,
      levels = c("Children", "Teens", "Young Adults", "Adults", "Middle Age", "Old", "Check")
    )
  ) %>%
  filter(
    Used_Antibiotics_Past_6_months != "Missing",
    Owns_farm_animals != "Missing",
    Owns_Poultry_farm != "Missing",
    Ever_used_antibiotics != "Unsure",
    Used_Antibiotics_Past_6_months != "Unsure"
  )

# Confirm N = 529 (189 cases, 340 controls)
stopifnot(nrow(Original_joined) == 529)

# Formatting helpers
fmt_num <- function(x, digits = 1) {
  val <- round(x, digits)
  ifelse(
    abs(val - round(val)) < 1e-9,
    as.character(as.integer(round(val))),
    formatC(val, format = "f", digits = digits)
  )
}

fmt_p <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("-")
  if (p < 0.001) return("<0.001")
  val <- round(p, 3)
  ifelse(
    abs(val - round(val, 2)) < 1e-9,
    formatC(val, format = "f", digits = 2),
    formatC(val, format = "f", digits = 3)
  )
}

# Compute count, percentage, and exact 95% CI using shared denominator N = nrow(data)
calc_prop <- function(data, col_sym) {
  n <- nrow(data)
  if (n == 0) {
    return(tibble(n_pos = 0L, n_tot = 0L, cell = "-"))
  }
  # Coerce via as.character first so factor columns never inflate 0/1 to 1/2
  vals <- suppressWarnings(as.integer(as.character(data[[col_sym]])))
  x <- sum(dplyr::coalesce(vals, 0L) == 1L)
  ci <- stats::binom.test(x = x, n = n)$conf.int * 100
  pct <- (x / n) * 100
  cell_str <- if (x == 0) {
    "-"
  } else {
    paste0(x, "/", n, " (", fmt_num(pct, 1), "%; ", fmt_num(ci[1], 1), "–", fmt_num(ci[2], 1), ")")
  }
  tibble(n_pos = as.integer(x), n_tot = as.integer(n), cell = cell_str)
}

# Compute group p-value across categories for a given outcome using shared N per group
calc_group_p <- function(df_sub, grp_col, outcome_col) {
  d <- df_sub %>%
    mutate(
      .grp = as.character(.data[[grp_col]]),
      .out = as.integer(dplyr::coalesce(suppressWarnings(as.integer(as.character(.data[[outcome_col]]))), 0L) == 1L)
    ) %>%
    filter(!is.na(.grp), .grp != "")
  
  if (n_distinct(d$.grp) < 2 || n_distinct(d$.out) < 2) {
    return("-")
  }
  
  tab <- table(d$.grp, d$.out)
  chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
  
  p_val <- if (any(chi$expected < 5)) {
    stats::fisher.test(tab, simulate.p.value = nrow(tab) > 2 || ncol(tab) > 2)$p.value
  } else {
    chi$p.value
  }
  
  fmt_p(p_val)
}

# Summarize a grouping variable with shared N, single p-value per stratum, and single Stratum label
summarize_group <- function(df, group_var = NULL, group_label = "Overall") {
  if (is.null(group_var)) {
    g3_res <- calc_prop(df, "3GCR")
    cr_res <- calc_prop(df, "CR")
    return(tibble(
      Stratum = group_label,
      Category = "All participants",
      N = nrow(df),
      `3GCR n/N (% [95% CI])` = g3_res$cell,
      `3GCR p` = "-",
      `CR n/N (% [95% CI])` = cr_res$cell,
      `CR p` = "-"
    ))
  }
  
  d_valid <- df %>%
    mutate(.grp = as.character(.data[[group_var]])) %>%
    filter(!is.na(.grp), .grp != "")
  
  p_3gcr <- calc_group_p(d_valid, ".grp", "3GCR")
  p_cr   <- calc_group_p(d_valid, ".grp", "CR")
  
  d_valid %>%
    group_by(.grp) %>%
    group_modify(~ {
      g3_res <- calc_prop(.x, "3GCR")
      cr_res <- calc_prop(.x, "CR")
      tibble(
        Category = .y$.grp,
        N = nrow(.x),
        `3GCR n/N (% [95% CI])` = g3_res$cell,
        `CR n/N (% [95% CI])` = cr_res$cell
      )
    }) %>%
    ungroup() %>%
    select(-matches("^\\.grp$")) %>%
    mutate(
      Stratum = if_else(row_number() == 1L, group_label, ""),
      `3GCR p` = if_else(row_number() == 1L, p_3gcr, ""),
      `CR p` = if_else(row_number() == 1L, p_cr, "")
    ) %>%
    select(
      Stratum,
      Category,
      N,
      `3GCR n/N (% [95% CI])`,
      `3GCR p`,
      `CR n/N (% [95% CI])`,
      `CR p`
    )
}
# Build combined table on the 529 records
tbl_summary <- bind_rows(
  summarize_group(Original_joined, NULL, "Overall"),
  summarize_group(Original_joined, "participant_category", "Participant category"),
  summarize_group(Original_joined, "REGION", "Region"),
  summarize_group(Original_joined, "SEASON", "Season"),
  summarize_group(Original_joined, "DISTRICT", "District")
)

# Format as a journal-style flextable
ft <- flextable(tbl_summary) %>%
  theme_booktabs() %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 9.5, part = "all") %>%
  bold(part = "header") %>%
  align(j = 1:2, align = "left", part = "all") %>%
  align(j = 3, align = "right", part = "all") %>%
  align(j = 4:6, align = "center", part = "all") %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  add_footer_lines(
    "Values are n/N (%; 95% exact binomial confidence interval) using a common denominator N per group (N = 529). Group p-values were calculated across categories using Pearson's chi-square test or Fisher's exact test when expected cell counts were <5. '-' indicates zero detections or non-applicable."
  ) %>%
  fontsize(size = 8.5, part = "footer")

# 8. Save to Word (.docx) inside Results folder
if (!dir.exists("Results")) dir.create("Results", recursive = TRUE)

doc <- read_docx() %>%
  body_add_par(
    "Table 3. Prevalence of 3GCR and CR carriage overall and stratified by sample origin, region, season, and district (N = 529).",
    style = "Normal"
  ) %>%
  body_add_flextable(ft)

results_path <- normalizePath("Results", winslash = "/", mustWork = TRUE)
out_file <- file.path(results_path, "GCR_and_CR_Proportions_Table.docx")

tmp_file <- tempfile(fileext = ".docx")
print(doc, target = tmp_file)
file.copy(from = tmp_file, to = out_file, overwrite = TRUE)
################################################################################