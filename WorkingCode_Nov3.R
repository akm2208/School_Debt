library(tidyverse)  
library(lme4)       
library(broom)      
library(ineq)       
library(janitor)    

model_data <- read_csv("district_fiscal_master_analytic.csv", show_col_types = FALSE)

# Variable names were long and icky, renamed 
model_data <- model_data %>%
  rename(
    debt_per_student       = debt_ps,
    income_median          = income,
    property_tax_pc        = t06_pc,
    local_funding_share    = local_share,
    state_capital_aid_pc   = c11_pc,
    total_enrollment       = total_students_all_grades_excludes_ae_district_2021_22,
    state                  = state_abbr_district_latest_available_year,
    long_term_debt_outstanding = long_term_debt_outstanding_at_end_of_fy_41f_district_finance_2021_22) %>%
  # some of these were characters, converted all to numbers. Some of the states had some extra spaces.
  mutate(locale_district_2021_22 = factor(locale_district_2021_22), state = str_trim(state)) %>%
  # Drop rows with invalid or missing key values
  filter(total_enrollment > 0, is.finite(debt_per_student))

# I manually assigned fips codes because i kept running into issues with this in the master dataset
fips_to_state <- c(
  "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE",
  "11"="DC","12"="FL","13"="GA","15"="HI","16"="ID","17"="IL","18"="IN","19"="IA",
  "20"="KS","21"="KY","22"="LA","23"="ME","24"="MD","25"="MA","26"="MI","27"="MN",
  "28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH","34"="NJ","35"="NM",
  "36"="NY","37"="NC","38"="ND","39"="OH","40"="OK","41"="OR","42"="PA","44"="RI",
  "45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA",
  "54"="WV","55"="WI","56"="WY")

# then making sure that every row has a valid state code, kept running into issues with the state ffects steps
model_data <- model_data %>%
  mutate(
    leaid_str  = sprintf("%07d", as.numeric(leaid)),
    state_fips = substr(leaid_str, 1, 2),
    state      = if_else(is.na(state) | state == "", fips_to_state[state_fips], state)
  ) %>%
  select(-leaid_str, -state_fips)

# computed log1p median income, log transformed pop density, flags the top 25% districts by child poverty rate
# create a binary indicator for whether a district has debt or not. if a district has any debt above 0 means has_debt=1
model_data <- model_data %>%
  mutate(
    log_income       = log1p(income_median),
    log_pop_density  = log1p(pop_density),
    high_poverty     = if_else(
      child_poverty_rate >= quantile(child_poverty_rate, 0.75, na.rm = TRUE), 1, 0
    ),
    has_debt         = if_else(debt_per_student > 0, 1, 0)
  )

# check of sample size by debt status
table(model_data$has_debt)

# make sure the variables are numerical and not characters
# compute % nonwhite enrollment
model_data <- model_data %>%
  mutate(
    white_students_district_2021_22 = as.numeric(white_students_district_2021_22),
    total_race_ethnicity_district_2021_22 = as.numeric(total_race_ethnicity_district_2021_22),
    pct_nonwhite = 100 * (1 - (white_students_district_2021_22 / total_race_ethnicity_district_2021_22)))

# -----------------------------
# Model 1 Who borrows at all?
# ------------------------------
model_borrow_any <- glmer(has_debt ~ high_poverty + log_pop_density + (1 | state), data = model_data, family = binomial)
summary(model_borrow_any)

# --------------------------------
# Equity gap calculation 
# ------------------------------
# we calc the equity gap based on districts that have non-zero debt
borrowers <- model_data %>% filter(has_debt == 1)

# v basic expected borrowing based on population density
model_base_density <- lm(log1p(debt_per_student) ~ log_pop_density, data = borrowers)

# calculate residuals from the model "equity gap"
borrowers <- borrowers %>%
  mutate(
    expected_log_debt_density = predict(model_base_density, newdata = borrowers),
    equity_gap = log1p(debt_per_student) - expected_log_debt_density
  )

# Visualize distribution of equity gaps
ggplot(borrowers, aes(x = equity_gap)) +
  geom_histogram(bins = 40, fill = "steelblue", color = "white") +
  labs(
    title = "Distribution of Fiscal Equity Gaps (Borrowing Districts Only)",
    x = "Equity gap (log debt − expected log debt)",
    y = "Number of districts"
  )

# Gini coefficient 
ineq(abs(borrowers$equity_gap), type = "Gini")

# -----------------------------
# Model 2 - In the districts that do borrow, what determines who borrows more or less than expected? 
# ------------------------------
# States known to offer credit-enhancement or guarantee programs
credit_states <- c("TX","NV","UT","WA","OR","MI","ID","MN","SC","WV","MO","GA","IN","OH", "VA","MA","NY","AR","CO","NM","MS","PA","KY","NJ")

borrowers <- borrowers %>% mutate(credit_program = if_else(state %in% credit_states, 1, 0))

# Full three-way mixed effects model
model_equity_final <- lmer(equity_gap ~ high_poverty * credit_program * pct_nonwhite + (1 | state), data = borrowers)

summary(model_equity_final)

#Gini calc on model 2
borrowers_used <- model_equity_final@frame
borrowers_used$resid_final <- resid(model_equity_final)
ineq(abs(borrowers_used$resid_final), type = "Gini")

# -----------------------------
# Model 3 - Who does not borrow (zero-debt districts), and why?
# ------------------------------
# filter on zero debt only and standardize variables 
nonborrowers <- model_data %>%
  filter(has_debt == 0) %>%
  mutate(
    poverty_z      = scale(child_poverty_rate),
    pct_nonwhite_z = scale(pct_nonwhite),
    density_z      = scale(log_pop_density)
  )

# Quick summary to describe this group
nonborrowers %>%
  summarise(
    n_zero_debt  = n(),
    mean_income  = mean(income_median, na.rm = TRUE),
    mean_poverty = mean(child_poverty_rate, na.rm = TRUE),
    mean_tax     = mean(property_tax_pc, na.rm = TRUE),
    mean_density = mean(pop_density, na.rm = TRUE)
  )

# create classifications on affluent/vulnerable/mixed 
median_income_all  <- median(model_data$income_median, na.rm = TRUE)
median_tax_all     <- median(model_data$property_tax_pc, na.rm = TRUE)

nonborrowers <- nonborrowers %>%
  mutate(nonborrower_type = case_when(
    income_median > median_income_all & property_tax_pc > median_tax_all ~ "Affluent self-funded",
    income_median <= median_income_all & property_tax_pc <= median_tax_all ~ "Credit-excluded vulnerable",
    TRUE ~ "Mixed / ambiguous"))

# Scatterplot to show the three categories of zero debt districts 
ggplot(nonborrowers, aes(x = income_median, y = property_tax_pc, color = nonborrower_type)) +
  geom_point(alpha = 0.6) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    title = "Two Faces of Zero-Debt Districts",
    x = "Median Household Income (log scale)",
    y = "Per Capita Property Tax Revenue (log scale)",
    color = "Type of Non-Borrower"
  ) +
  theme_minimal()

# create a binary indicator that determines whether something is affluent or vulnerable or mixed 
nonborrowers <- nonborrowers %>% mutate(is_affluent = if_else(nonborrower_type == "Affluent self-funded", 1, 0))

# the model below estimates the likelihood a zero-debt district is affluent/self-funded v. vulnerable 
model_affluent_choice <- glm(is_affluent ~ log_income + log_pop_density + pct_nonwhite, data = nonborrowers, family = binomial(link = "logit"))
summary(model_affluent_choice)

# scaling some more variables
nonborrowers <- nonborrowers %>% mutate(log_income_z = scale(log_income), density_z = scale(log_pop_density), pct_nonwhite_z = scale(pct_nonwhite))

#--------------------
# Interaction models based on model 3
#-------------------
# Income × Density
model_income_density_re <- glmer(is_affluent ~ log_income_z * density_z + pct_nonwhite_z + (1 | state), data = nonborrowers, family = binomial)
summary(model_income_density_re)

# Race × Density
model_race_density_re <- glmer(is_affluent ~ pct_nonwhite_z * density_z + log_income_z + (1 | state), data = nonborrowers, family = binomial)
summary(model_race_density_re)

# Income × Race
model_income_race_re <- glmer(is_affluent ~ log_income_z * pct_nonwhite_z + density_z + (1 | state),  data = nonborrowers,  family = binomial)
summary(model_income_race_re)
