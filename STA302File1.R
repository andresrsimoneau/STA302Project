library(data.table)
library(dplyr)

scf_original <- fread(
  "SCF_full_unedited.csv",
  select = c("x4002", "x4003", "yy1", "y1")
)

# Save the term-policy extract and read it as a base R data frame.
write.csv(scf_original, "SCF_original.csv", row.names = FALSE)
life_data <- read.csv("SCF_original.csv")

trimmed_data <- life_data %>%
  select(y1, yy1, x4002, x4003) %>%
  filter(x4002 == 1, x4003 > 0)

# The public summary extract supplies the predictors.
scf_summary <- read.csv("SCFP2022.csv")
names(scf_summary) <- tolower(names(scf_summary))

# Join on the record ID (y1) and family ID (yy1).
ultimate_data <- left_join(trimmed_data, scf_summary, by = c("y1", "yy1"))
ultimate_data$implicate <- ultimate_data$y1 %% 10

# Keep implicate 1 so each family appears once in this analysis.
implicate_1 <- filter(ultimate_data, implicate == 1)

# Convert term coverage to the 2025-dollar basis of the summary extract.
# Price indices are from the Federal Reserve SCF summary extract program.
scf_price_index_2022 <- 4376
scf_price_index_2025 <- 4789
coverage_to_2025 <- scf_price_index_2025 / scf_price_index_2022

implicate_1 <- implicate_1 %>%
  mutate(term_coverage_2025 = x4003 * coverage_to_2025)

# Scale monetary predictors per $100,000 and center age at 50 years.
# Factor levels below set the reference groups for regression.
analysis_data <- implicate_1 %>%
  mutate(
    normal_income_c = norminc / 100000 - 1,
    debt_100k = debt / 100000,
    assets_100k = (fin - cashli) / 100000,
    age_c = (age - 50) / 10,

    children = factor(
      ifelse(kids > 0, "Yes", "No"),
      levels = c("No", "Yes")
    ),

    partnered = factor(
      ifelse(married == 1, "Yes", "No"),
      levels = c("No", "Yes")
    ),

    homeowner = factor(
      ifelse(hhouses == 1, "Yes", "No"),
      levels = c("No", "Yes")
    ),

    # EDCL 4 = bachelor's degree or higher; 1-3 = below bachelor's.
    education = factor(
      ifelse(edcl == 4, "Bachelor+", "Below bachelor"),
      levels = c("Below bachelor", "Bachelor+")
    ),

    # OCCAT2: 1-3 are occupation groups; 4 means not working.
    employment = factor(
      ifelse(occat2 == 4, "Not working", "Working"),
      levels = c("Not working", "Working")
    )
  )
