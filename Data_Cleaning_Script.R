library(dplyr)
library(readr)

# Note this part is completed by Jeffrey and Dongchi primarily
# Reviewed by Neha and Vaibhavi

# File Paths --------------------------------------------------------------


## file paths from the data/raw folder

raw_dir <- "data/raw"
raw_A2E <- file.path(raw_dir, "NAWS_A2E1103.csv")
raw_F2Y <- file.path(raw_dir, "NAWS_F2Y1103.csv")
out_dir <- "data/clean"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
t0 <- Sys.time()
source("Data_Cleaning_Script.R", echo = FALSE)

## Logging N after every step ##

flow <- tibble(step = character(), n = integer())
log_n <- function(df, label) {
  flow <<- bind_rows(flow, tibble(step = label, n = nrow(df)))
  message(label, ": ", nrow(df))
  invisible(df)

}

# Step 1. Read and Merge Data ---------------------------------------
# A2E (200 demographic columns) and F2Y (160 job/income columns) are two halves of the same NAWS interview, joined on `FWID`. The three `stopifnot` lines are integrity gates rather than analysis: `FWID` is unique in each file, the two files cover exactly the same workers, and `FY`/`PWTYCRD` agree across them. Because they agree, the F2Y copies are dropped before joining so you get `FY` once instead of `FY.x`/`FY.y`.

a2e <- read_csv(raw_A2E, show_col_types = FALSE, guess_max = 100000)
f2y <- read_csv(raw_F2Y, show_col_types = FALSE, guess_max = 100000)
dim(a2e); dim(f2y)

## Check FWID is clean and 1:1 ##
stopifnot(!anyDuplicated(a2e$FWID), !anyDuplicated(f2y$FWID))
stopifnot(setequal(a2e$FWID, f2y$FWID))

## check FY and PWRYCRD agree across files ##

chk <- inner_join(select(a2e, FWID, FY, PWTYCRD),
                  select(f2y, FWID, FY, PWTYCRD), by = "FWID")
stopifnot(all(chk$FY.x == chk$FY.y),
          isTRUE(all.equal(chk$PWTYCRD.x, chk$PWTYCRD.y)))

## Merging ##

naws <- inner_join(a2e, select(f2y, -FY, -PWTYCRD), by = "FWID")
log_n(naws, "Merged NAWS FY1989-2022")

# CHECKPOINT 1: 73,909 rows x 357 columns
dim(naws)

## Step 2. Restrict Time Periods FY2020-2022 (from 2015-2022) ##

d <- filter(naws, between(FY, 2020, 2022))
  
log_n(d, "FY2020-2022")
table(d$FY)

## check ##


## Step 3. Restrict to Foreign-born ##
## Why restrict? Structural Positivity Violation; US Born workers are 
## citizens, so P(unauthorized | US-born) = 0
## NOTE: We use FOREIGNB, not A07 != 1. People born in Puerto Rico (A07 = 2)
## are US citizens. FOREIGNB codes them as 0 (there are 16 workers here)

sum(is.na(d$FOREIGNB))        # how many NA we're dropping (we expect 1)
d <- filter(d, FOREIGNB == 1)
log_n(d, "Foreign-born (FOREIGNB == 1)")

## Step 4. Exposure A 
## Logic: currstat is 1 citizen, 2 green card, 3 other work authorization,
## 4 unauthorized. A = 1 means unauthorized; A = 0 pools 1-3.

d <- d |>
  mutate(A = case_when(
    currstat == 4 ~ 1,
    currstat %in% c(1, 2, 3) ~ 0
  ))

table(d$currstat, d$A, useNA = "ifany")

# 28 workers (1.0%) have missing currstat. Excluded: status undefined,
# so they're outside the target population. Assumes missingness is
# unrelated to Y given W; plausibly violated (refusal may track
# unauthorized status), but too few workers to matter. Note as a limitation.

sum(is.na(d$A))                          # 28
d <- filter(d, !is.na(A))
log_n(d, "Non-missing exposure (currstat)")   # 2763
table(d$A)                               # 0: 1028, 1: 1735

nrow(d)
## Step 5: Outcome Y (and certain only)
## logic: D23 asks whether you WOULD get paid while recurperating if injuired.
## Perceived coverage, not actual receipt of coverage.
## Codes: 0 No, 1 Yes, 95 Don't know (9/96 are already NA in the CSV).
## Primary Y: 1 if D23 == 1; 0 if D23 is 0 or 95
## We keep a 0/1 flag for D23 == 95; "Don't Know" portion is a finding
## We assume it will be higher among unauthorized workers.

d <- d |>
  mutate(
    Y = case_when(                 # primary: DK counted as no coverage
      D23 == 1 ~ 1,
      D23 %in% c(0, 95) ~ 0
    ),
    Y_cert = case_when(            # sensitivity: certain answers only
      D23 == 1 ~ 1,
      D23 == 0 ~ 0                 # 95 matches nothing -> NA
    ),
    D23_dk = as.integer(D23 == 95) # 1 if "don't know", else 0
  )

## sanity check

table(d$D23, d$Y,      useNA = "ifany")
table(d$D23, d$Y_cert, useNA = "ifany")
table(d$D23, d$D23_dk, useNA = "ifany")

stopifnot(!anyNA(d$Y))                       # errors if any Y is missing
log_n(d, "Non-missing outcome (D23)")        # 2763

## Step 6. Undocumented codes <- NA
table(d$D11,  useNA = "ifany")   # codebook: 1-4 only
table(d$CROP, useNA = "ifany")   # codebook: 1-5 only
table(d$A09,  useNA = "ifany")   # codebook: 0-16
table(d$B07,  useNA = "ifany")   # codebook: 1-4
table(d$B01,  useNA = "ifany")   # codebook: 1-5, 7

d <- d %>%
  mutate(
    D11  = na_if(D11, 97),
    CROP = if_else(CROP %in% c(128, 997), NA_real_, CROP),
    A09  = if_else(A09 > 16, NA_real_, A09),
    B07  = if_else(B07 == 8, NA_real_, B07)
  )

# Confirm: bad codes gone, NA counts as expected
table(d$D11,  useNA = "ifany")   # NA = 43
table(d$CROP, useNA = "ifany")   # NA = 13
table(d$A09,  useNA = "ifany")   # NA = 11
table(d$B07,  useNA = "ifany")   # NA = 4
nrow(d)                          # still 2763

flow
dim(d)


# Step 7. Derived Covariates ----------------------------------------------

d <- d %>%
  mutate(
    region = factor(REGION6,
                    levels = 1:6,
                    labels = c("East", "Southeast", "Midwest",
                               "Southwest", "Northwest", "California")),
    ca = if_else(REGION6 == 6, 1, 0),
    origin3 = factor(case_when(
      is.na(A07) ~ NA_character_,     # keep missing as missing
      A07 == 3 ~ "Mexico",
      A07 == 4 ~ "Central America",
      TRUE ~ "Other"                  
    ), levels = c("Mexico", "Central America", "Other")),
    educ_yrs = A09,
    entry_year = A08,
    A05 = factor(A05),
    D11 = factor(D11),
    CROP = factor(CROP),
    EMPLOYED = factor(EMPLOYED),
    B07 = factor(B07),
    FY = factor(FY)
  )

table(d$REGION6, d$region, useNA = "ifany")
table(d$A07, d$origin3, useNA = "ifany")
table(d$ca, useNA = "ifany")
summary(d$entry_year)
str(d[, c("region", "origin3", "ca", "entry_year", "A05", "D11",
          "CROP", "EMPLOYED", "B07", "FY")])

nrow(d)


# Step 8.  Keep only the analytic columns. --------------------------------

d <- d %>%
  select(
    # IDs and survey design
    FWID, FY, PWTYCRD,
    # Exposure
    A, currstat,
    # Outcome
    Y, Y_cert, D23_dk, D23,
    # Pre-exposure covariates
    AGE, GENDER, educ_yrs, Indigenous, origin3, entry_year, region, ca,
    # Post-exposure covariate for the full set
    A05, B07, NUMYRSFW, EMPLOYED, D11, WAGET1, CROP, ACCOMP, MIGRANT
      )

dim(d)
names(d)


# Step 9: final checks before handoff to team -----------------------------

# 1. Exposure x outcome: the core 2x2
table(d$A, d$Y)
prop.table(table(d$A, d$Y), 1)       # row %: coverage within each group

# 2. Missingness, every column
colSums(is.na(d))

# 3. Thin cells: positivity warning signs
table(d$Indigenous, d$A)
table(d$region, d$A)

# 4. Continuous variables: any impossible values?
summary(d[, c("AGE", "entry_year", "NUMYRSFW", "WAGET1", "educ_yrs")])

# 5. Complete cases on the agreed W
W_vars <- c("GENDER", "AGE", "origin3", "Indigenous", "educ_yrs",
            "FY", "entry_year", "region")
sum(complete.cases(d[, W_vars]))


# Step 10: Write Outputs --------------------------------------------------

# 1. Analytic dataset (.rds keeps factor levels and types; .csv for anyone not using R)
saveRDS(d, file.path(out_dir, "naws_analytic_fy2022.rds"))
write_csv(d, file.path(out_dir, "naws_analytic_fy2022.csv"))

# 2. Flow log: how we got from 73,909 to 2,763
write_csv(flow, file.path(out_dir, "flow_log.csv"))

# 3. Data dictionary: one row per column
dict <- tibble(
  column = names(d),
  type   = sapply(d, function(x) class(x)[1]),
  n_missing = colSums(is.na(d)),
  label = c(
    "Worker ID", "Survey fiscal year", "Survey weight (multi-year)",
    "Unauthorized (1) vs authorized (0)", "Legal status, raw (1 cit, 2 GC, 3 other auth, 4 unauth)",
    "Perceives workers' comp coverage (DK = 0)", "Perceived coverage, certain answers only (DK = NA)",
    "Answered don't know to D23", "D23 raw (0 no, 1 yes, 95 DK)",
    "Age (years)", "Gender (0 male, 1 female)", "Years of schooling (A09)",
    "Indigenous (0/1)", "Country of birth (Mexico / Central America / Other)",
    "Year first entered US (A08)", "Region of interview (REGION6)", "Works in California (0/1)",
    "Marital status (A05)", "English speaking ability (B07)", "Years since first US farmwork",
    "Employer type (1 grower, 2 FLC)", "Pay type (D11)", "Hourly wage, main task (US$)",
    "Crop at interview", "Lives with nuclear family (0/1)", "Migrant, mobility not visa (0/1)"
  ),
  role = c(
    "ID", "W6", "design", "exposure", "source of A",
    "outcome", "sensitivity outcome", "descriptive", "source of Y",
    "W2", "W1", "W5", "W4", "W3", "W7", "W8", "CA sensitivity subset",
    rep("full-set sensitivity (post-exposure)", 9)
  )
)
write_csv(dict, file.path(out_dir, "data_dictionary.csv"))

# 4. Reproducibility record
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))

dict   # look it over
flow   # 5 rows
