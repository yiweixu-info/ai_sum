# =============================================================================
# data_processing.R
# Builds the analysis dataset `df` from the two anonymized data files.
#
# Inputs  data/df_anonymized.csv             Qualtrics survey export (anonymized)
#         data/prolific_demo_anonymized.csv  Prolific submission status (anonymized)
# Output  `df` in the R session, and output/processed_data.csv
#
# Run from the repository root (data_analysis.Rmd sources this file).
# =============================================================================

library(dplyr)

# ---- 1. Read the survey data -------------------------------------------------
# The Qualtrics export has 3 header rows: variable names, question wording and
# import IDs. Read the first as column names, drop the other two, then let R
# convert each column to its proper type (blank cells become NA).
df <- read.csv("data/df_anonymized.csv")
df <- df[-c(1:2), ]
df <- type.convert(df, as.is = TRUE, na.strings = c("", "NA"))

# ---- 2. Keep participants whose Prolific submission was approved ------------
# 2,025 survey responses -> 2,004 approved participants.
prolific <- read.csv("data/prolific_demo_anonymized.csv")
approved_ids <- prolific$participant_id[prolific$Status == "APPROVED"]
df <- df[df$participant_id %in% approved_ids, ]

# Prolific-recorded completion time (used for the median completion time)
df <- left_join(df, prolific[, c("participant_id", "Time.taken")], by = "participant_id")

# ---- 3. Outcome and covariate variables -------------------------------------
# Each participant saw one of four topics, so each measure exists in four
# topic-specific columns (rm = raw milk, wf = water fluoridation,
# as = artificial sweeteners, gm = GMO foods). For each participant we take the
# value from the topic they were assigned.
topics <- c("rm", "wf", "as", "gm")
first_non_missing <- function(cols) do.call(coalesce, unname(as.list(df[cols])))

df$Age <- as.numeric(df$Age)

# Issue attitudes: mean of 3 six-point items (bad-good, harmful-beneficial, foolish-wise)
for (t in topics) {
  df[[paste0("att_", t)]] <- rowMeans(df[paste0("att_", t, "_", 1:3)], na.rm = TRUE)
}
df$attitude <- first_non_missing(paste0("att_", topics))

# Individual attitude items across topics (used for Cronbach's alpha)
for (i in 1:3) df[[paste0("att_", i)]] <- first_non_missing(paste0("att_", topics, "_", i))

# Behavioral intention (single item)
df$behavior <- first_non_missing(paste0("int_", topics))

# Policy support (single item), reverse-coded so higher = more pro-topic
df$policy <- 7 - first_non_missing(paste0("policy_", topics))

# Issue familiarity (single item)
df$familiar <- first_non_missing(paste0("familiar_", topics, "_1"))

# General trust in AI, and user-experience items about the AI summary
df$ai_trust      <- as.numeric(df$ai_trust_1)
df$sum_trust     <- as.numeric(df$sum_trust_1)
df$sum_useful    <- as.numeric(df$sum_useful_1)
df$sum_futureuse <- as.numeric(df$sum_use)   # 1 = would disable, 2 = would keep

# ---- 4. Experimental condition and topic -------------------------------------
# Qualtrics recorded a page-submit time only for the stimulus page each
# participant was shown (one of 4 topics x 5 conditions = 20 pages), so the
# non-missing timer identifies the assigned cell.
condition_labels <- c(b_t  = "benefit_top", b_m  = "benefit_mid",
                      h_t  = "harm_top",    h_m  = "harm_mid",
                      ctrl = "control")
cells <- expand.grid(topic = topics, cond = names(condition_labels), stringsAsFactors = FALSE)
cells$timer <- paste0("time_", cells$topic, "_", cells$cond, "_Page.Submit")

saw_page <- !is.na(as.matrix(df[cells$timer]))
stopifnot(all(rowSums(saw_page) == 1))          # every participant saw exactly one page
assigned <- cells[max.col(saw_page, ties.method = "first"), ]

df$topic     <- toupper(assigned$topic)                        # RM, WF, AS, GM
df$condition <- unname(condition_labels[assigned$cond])        # 5 conditions
df$direction <- sub("_.*", "", df$condition)                   # benefit, harm, control
df$position  <- ifelse(df$condition == "control", "control",
                       sub(".*_", "", df$condition))           # top, mid, control

# Dummy codes used in the moderation (Johnson-Neyman) models
df$benefit_top       <- as.numeric(df$condition == "benefit_top")
df$benefit_mid       <- as.numeric(df$condition == "benefit_mid")
df$harm_top          <- as.numeric(df$condition == "harm_top")
df$harm_mid          <- as.numeric(df$condition == "harm_mid")
df$control           <- as.numeric(df$condition == "control")
df$direction_benefit <- as.numeric(df$direction == "benefit")
df$direction_harm    <- as.numeric(df$direction == "harm")

# ---- 5. Save the processed data ---------------------------------------------
dir.create("output", showWarnings = FALSE)
write.csv(df, "output/processed_data.csv", row.names = FALSE)
