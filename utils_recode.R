# utils_recode.R
# Shared recoding helpers for WVS Wave 7 Bolivia analysis
# Direction convention:
#   Higher deprivation = worse material conditions
#   Higher Q50/Q49 = better wellbeing (1=worst, 10=best, kept as-is)
#   Higher Q46 = happier (reversed from questionnaire 1=Very happy)

# ── WVS missing-value labels ──────────────────────────────────────────────────
wvs_missing <- c(
  "Don't know", "No answer", "Not applicable",
  "Missing; Not asked in survey", "Not asked in this country",
  "Not asked in survey", "No answer/Refused",
  "-1", "-2", "-3", "-4", "-5"
)

# Convert WVS missing labels to NA, return character vector
na_wvs <- function(x) {
  x <- trimws(x)
  x[x %in% wvs_missing] <- NA
  x
}

# Convert a character vector to integer (for numeric-looking WVS columns)
to_int <- function(x) {
  x <- na_wvs(x)
  suppressWarnings(as.integer(x))
}

# Map an ordered text vector to integers given an explicit level vector
# level_vec: character vector from lowest to highest numeric value
# reverse: if TRUE, highest label → lowest integer (e.g. deprivation direction)
map_ordered <- function(x, level_vec, reverse = FALSE) {
  x <- na_wvs(x)
  n <- length(level_vec)
  lookup <- setNames(seq_len(n), level_vec)
  result <- lookup[x]
  names(result) <- NULL
  if (reverse) result <- (n + 1L) - result
  as.integer(result)
}

# ── Specific label maps ───────────────────────────────────────────────────────

# Q46 Happiness: questionnaire 1=Very happy … 4=Not at all happy
# Reversed so higher = happier
recode_q46 <- function(x) {
  map_ordered(x,
    level_vec = c("Very happy", "Quite happy", "Not very happy", "Not at all happy"),
    reverse = TRUE)
}

# Q49 Life satisfaction, Q50 Financial satisfaction: stored as numeric strings "1"–"10"
recode_10pt <- function(x) to_int(x)

# Deprivation items Q51/Q52/Q53/Q54/Q55: Often=1 Sometimes=2 Rarely=3 Never=4
# Reversed so higher = worse (more deprived)
recode_deprivation <- function(x) {
  map_ordered(x,
    level_vec = c("Often", "Sometimes", "Rarely", "Never"),
    reverse = TRUE)
}

# Q56 standard of living vs parents
# "Better off"=3, "Or about the same"=2, "Worse off"=1
recode_q56 <- function(x) {
  map_ordered(x,
    level_vec = c("Worse off", "Or about the same", "Better off"))
}

# Q57 general social trust
# 1=Most can be trusted, 2=Need to be very careful (recode so higher = more trust)
recode_q57 <- function(x) {
  map_ordered(x,
    level_vec = c("Need to be very careful", "Most people can be trusted"),
    reverse = FALSE)
}

# Trust in groups Q58–Q63: 1=Trust completely … 4=Do not trust at all
# Reversed so higher = more trust
recode_trust <- function(x) {
  map_ordered(x,
    level_vec = c("Do not trust at all", "Do not trust very much",
                  "Trust somewhat", "Trust completely"),
    reverse = FALSE)
}

# Institutional confidence Q64–Q89: 1=A great deal … 4=None at all
# Reversed so higher = more confidence
recode_confidence <- function(x) {
  map_ordered(x,
    level_vec = c("None at all", "Not very much", "Quite a lot", "A great deal"),
    reverse = FALSE)
}

# Q112/Q120 corruption scale – stored as numeric "1"–"10"
recode_10pt_corrupt <- function(x) to_int(x)

# Q113–Q117 corruption among officials: None/Few/Most/All
recode_corruption_officials <- function(x) {
  map_ordered(x,
    level_vec = c("None of them", "Few of them", "Most of them", "All of them"))
}

# Q118 bribe necessity: Never/Rarely/Frequently/Always
recode_q118 <- function(x) {
  map_ordered(x,
    level_vec = c("Never", "Rarely", "Frequently", "Always"))
}

# Q142/Q143 worry: Not at all / Not much / Somewhat / Very much (or A great deal)
recode_worry <- function(x) {
  x <- na_wvs(x)
  lookup <- c(
    "Not at all"     = 1L,
    "Not much"       = 2L,
    "Somewhat"       = 3L,
    "Very much"      = 4L,
    "A great deal"   = 4L   # treat as equivalent to "Very much"
  )
  result <- lookup[x]
  names(result) <- NULL
  result
}

# Q224–Q234 election fairness (and similar): 1=Not at all often … 4=Very often
recode_election <- function(x) {
  map_ordered(x,
    level_vec = c("Not at all often", "Not often", "Often", "Very often"))
}

# Q250 democracy importance: stored as numeric "1"–"10"
recode_10pt_democracy <- function(x) to_int(x)

# Q251 democracy level (current country): stored as numeric "1"–"10"
# Q252 satisfaction with democracy: 1=Not satisfied at all … 4=Very satisfied
recode_q252 <- function(x) {
  map_ordered(x,
    level_vec = c("Not satisfied at all", "Not very satisfied",
                  "Rather satisfied", "Very satisfied"))
}

# Q279 employment status – keep as factor (categorical)
recode_employment <- function(x) {
  x <- na_wvs(x)
  factor(x)
}

# Q286 financial buffer
recode_q286 <- function(x) {
  map_ordered(x,
    level_vec = c(
      "We don't have enough money and struggle",
      "We struggle on our present income",
      "Just get by",
      "We live comfortably on our present income"
    ))
}

# Q287 social class
recode_q287 <- function(x) {
  map_ordered(x,
    level_vec = c("Lower class", "Working class", "Lower middle class",
                  "Upper middle class", "Upper class"))
}

# Q288 income decile – stored as text labels like "Third step", "First step", etc.
recode_q288 <- function(x) {
  x <- na_wvs(x)
  lookup <- c(
    "First step"  = 1L, "Second step" = 2L, "Third step"  = 3L,
    "Fourth step" = 4L, "Fifth step"  = 5L, "Sixth step"  = 6L,
    "Seventh step"= 7L, "Eighth step" = 8L, "Ninth step"  = 9L,
    "Tenth step"  = 10L
  )
  result <- lookup[x]
  names(result) <- NULL
  result
}

# Q260 sex: Male=1, Female=0
recode_sex <- function(x) {
  x <- na_wvs(x)
  ifelse(x == "Male", 1L, ifelse(x == "Female", 0L, NA_integer_))
}

# Q262 age – stored as numeric string
recode_age <- function(x) to_int(x)

# Q270 household size – numeric string
recode_hhsize <- function(x) to_int(x)

# Q273 marital status – keep as factor
recode_marital <- function(x) {
  x <- na_wvs(x)
  factor(x)
}

# Q274 number of children – extract integer from labels like "3 children"
recode_children <- function(x) {
  x <- na_wvs(x)
  x[x == "No children"] <- "0"
  suppressWarnings(as.integer(gsub("[^0-9]", "", x)))
}

# Q275 education (ISCED) – ordered
recode_education <- function(x) {
  map_ordered(x,
    level_vec = c(
      "No formal education (ISCED 0)",
      "Incomplete primary school (ISCED 1)",
      "Complete primary school (ISCED 1)",
      "Incomplete secondary school: technical/vocational type (ISCED 2)",
      "Complete secondary school: technical/vocational type (ISCED 2)",
      "Incomplete secondary school: university-preparatory type (ISCED 2)",
      "Complete secondary school: university-preparatory type (ISCED 2)",
      "Some university-level education, without degree (ISCED 5)",
      "Upper secondary education (ISCED 3)",
      "Post-secondary non-tertiary education (ISCED 4)",
      "Bachelor or equivalent (ISCED 6)",
      "Master or equivalent (ISCED 7)",
      "Doctoral or equivalent (ISCED 8)"
    ))
}

# H_URBRURAL: Urban=1, Rural=0
recode_urban <- function(x) {
  x <- na_wvs(x)
  ifelse(x == "Urban", 1L, ifelse(x == "Rural", 0L, NA_integer_))
}

# Q263 born in country: simple binary
recode_born_country <- function(x) {
  x <- na_wvs(x)
  ifelse(x == "I am born in this country", 1L, 0L)
}

# Q106–Q111 economic value scales – stored as numeric "1"–"10"
recode_10pt_values <- function(x) to_int(x)
