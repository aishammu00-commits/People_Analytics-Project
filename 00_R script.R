# ==============================================================================
# HELIOS BANK - UPSKILLING / RESKILLING ANALYTICS   (People Analytics, Group X)
# ------------------------------------------------------------------------------
# Techniques : (1) K-means clustering of skill gaps  (2) Text mining of feedback
#              (3) Logistic regression on pilot certification
#              (4) Training-history effectiveness + retirement triage
# Run order  : Run the WHOLE file once (Ctrl+Shift+S in RStudio), or go section
#              by section with Ctrl+Enter. Every section prints what it found.
# Outputs    : everything is saved in the "outputs" folder (tables = CSV, charts = PNG)
# ==============================================================================

# ---- 0. SETUP -----------------------------------------------------------------
# Run this line ONCE in the console if packages are missing:
# install.packages(c("tidyverse", "cluster", "pROC", "broom"))

suppressPackageStartupMessages({
  library(tidyverse)   # dplyr, tidyr, ggplot2, stringr, readr, purrr
  library(lubridate)   # dates
  library(cluster)     # silhouette
  library(pROC)        # ROC / AUC
  library(broom)       # tidy model output
})

DATA_DIR <- "."        # <- folder containing the 7 CSV files (e.g. "C:/Users/you/helios")
OUT_DIR  <- "outputs"
dir.create(OUT_DIR, showWarnings = FALSE)

ANALYSIS_DATE   <- as.Date("2026-11-10")
SWITCH_OFF_DATE <- ANALYSIS_DATE %m+% months(18)   # ASSUMPTION: legacy CBS off 18 months from today
K_OVERRIDE      <- NULL                             # set e.g. 4 to force the number of clusters
SCALE_GAPS      <- FALSE                            # FALSE = cluster on raw gap POINTS (all skills share the 0-100 scale; easier to explain)
TARGET_CERT_PROB <- 0.90                            # readiness goal: share of staff we want certified by go-live

set.seed(2026)

# ---- helper functions ----------------------------------------------------------
find_csv <- function(name) {
  hit <- list.files(DATA_DIR, pattern = paste0(name, "\\.csv$"), full.names = TRUE)
  if (length(hit) == 0) stop("Cannot find ", name, ".csv in ", normalizePath(DATA_DIR))
  hit[1]
}
read_raw <- function(name) {
  read_csv(find_csv(name), col_types = cols(.default = col_character()),
           na = c("", "NA", "N/A", "na", "NULL", "null"), show_col_types = FALSE)
}
num      <- function(x) suppressWarnings(parse_number(x))                       # "65%", "Rs. 4,910" -> number
clean_id <- function(x) str_to_upper(str_squish(x))                             # "hel00004 " -> "HEL00004"
in_range <- function(x, lo, hi) if_else(!is.na(x) & x >= lo & x <= hi, x, NA_real_)  # impossible values -> NA
to_flag  <- function(x) {                                                       # yes/Y/1 -> 1, no/N/0 -> 0
  v <- str_to_lower(str_squish(x))
  case_when(v %in% c("1", "yes", "y", "true") ~ 1L, v %in% c("0", "no", "n", "false") ~ 0L, TRUE ~ NA_integer_)
}
mixed_date <- function(x) {                                                     # handles 2026-05-11 AND 15/03/2026
  x <- str_squish(x)
  suppressWarnings(if_else(str_detect(x, "^\\d{4}-"), ymd(x), dmy(x)))
}
std_role <- function(x) {                                                       # ONE role list for employees + requirements
  k <- x %>% str_to_lower() %>% str_squish() %>% str_replace_all("\\s*/\\s*", "/")
  case_when(
    k %in% c("teller/cashier", "teller", "cashier", "clerk - cash")                         ~ "Teller / Cashier",
    k %in% c("customer service officer", "customer service", "cso")                          ~ "Customer Service Officer",
    k %in% c("relationship officer (retail)", "ro - retail", "retail ro", "relationship officer") ~ "Relationship Officer (Retail)",
    k %in% c("loan/credit officer", "credit officer", "loan officer")                        ~ "Loan / Credit Officer",
    k %in% c("branch operations officer (back-office)", "operations officer",
             "back office officer", "branch ops officer")                                    ~ "Branch Operations Officer (Back-office)",
    k %in% c("assistant branch manager", "asst branch manager", "abm")                       ~ "Assistant Branch Manager",
    k %in% c("branch manager", "bm")                                                         ~ "Branch Manager",
    k %in% c("trainee/probationary officer", "probationary officer", "trainee officer", "po") ~ "Trainee / Probationary Officer",
    TRUE ~ str_squish(x))
}
clean_log <- tibble(step = character(), detail = character())                  # we keep a cleaning log for the report
log_step <- function(step, detail) { clean_log <<- bind_rows(clean_log, tibble(step = step, detail = detail)); cat("-", step, ":", detail, "\n") }

# ==============================================================================
# 1. DATA CLEANING
# ==============================================================================
cat("\n===== 1. CLEANING =====\n")

# ---- 1a. Employees ---------------------------------------------------------------
emp_raw <- read_raw("employees")
emp <- emp_raw %>%
  mutate(
    emp_id        = clean_id(emp_id),
    business_unit = str_squish(business_unit),
    role          = std_role(role),
    branch_type   = case_when(
      str_detect(str_to_lower(branch_type), "metro")  ~ "Metro",
      str_detect(str_to_lower(branch_type), "semi")   ~ "Semi-urban",   # check 'semi' BEFORE 'urban'
      str_detect(str_to_lower(branch_type), "urban")  ~ "Urban",
      str_detect(str_to_lower(branch_type), "rural")  ~ "Rural"),
    branch_region = case_when(
      str_to_lower(str_squish(branch_region)) %in% c("w", "west")                        ~ "West",
      str_to_lower(str_squish(branch_region)) %in% c("n", "north")                       ~ "North",
      str_to_lower(str_squish(branch_region)) %in% c("e", "east")                        ~ "East",
      str_to_lower(str_squish(branch_region)) %in% c("s", "south", "southern")           ~ "South",
      str_to_lower(str_squish(branch_region)) %in% c("c", "central")                     ~ "Central",
      str_to_lower(str_squish(branch_region)) %in% c("ne", "northeast", "north-east")    ~ "North-East"),
    preferred_language = {
      v <- str_to_lower(str_squish(preferred_language))
      case_when(is.na(v) | v == "unknown" ~ "Unknown",
                v %in% c("english", "eng") ~ "English",
                str_detect(v, "hindi") ~ "Hindi",
                v %in% c("bengali", "bangla") ~ "Bengali",
                v %in% c("tamil", "tamizh") ~ "Tamil",
                TRUE ~ str_to_title(v))
    },
    gender = case_when(str_to_lower(str_squish(gender)) %in% c("male", "m") ~ "Male",
                       str_to_lower(str_squish(gender)) %in% c("female", "f") ~ "Female",
                       TRUE ~ "Unknown"),
    education = {
      v <- str_to_lower(str_squish(education))
      case_when(is.na(v) | v == "unknown" ~ "Unknown",
                v %in% c("12th / below", "12th", "hsc", "below graduation") ~ "12th or below",
                v %in% c("graduate", "b.com/b.a", "ug", "graduation") ~ "Graduate",
                v %in% c("post-graduate", "masters", "postgraduate", "pg") ~ "Post-graduate",
                v == "engineering degree" ~ "Engineering degree",
                str_detect(v, "professional|mba|caiib") ~ "Professional (CAIIB/MBA)",
                TRUE ~ "Unknown")
    },
    in_scope        = to_flag(in_scope_for_reskilling),
    date_of_birth   = mixed_date(date_of_birth),
    join_date       = mixed_date(join_date),
    retirement_date = mixed_date(retirement_date)
  )
n_before <- nrow(emp)
emp <- emp %>% distinct(emp_id, .keep_all = TRUE)
log_step("Employees: duplicates", paste(n_before - nrow(emp), "duplicate rows removed;", nrow(emp), "unique employees"))
log_step("Employees: label standardisation", "role, branch type, region, language, gender, education, in-scope flag and 3 date formats unified")

# if retirement date is missing, derive it (DOB + 60 years), as per data dictionary
emp <- emp %>% mutate(retirement_date = coalesce(retirement_date, date_of_birth %m+% years(60)),
                      age            = as.numeric(interval(date_of_birth, ANALYSIS_DATE) / years(1)),
                      tenure_yrs     = as.numeric(interval(join_date, ANALYSIS_DATE) / years(1)),
                      months_to_retire = as.numeric(interval(ANALYSIS_DATE, retirement_date) / months(1)),
                      retires_before_switchoff = retirement_date <= SWITCH_OFF_DATE)

branch <- emp %>% filter(in_scope == 1, business_unit == "Branch Banking")
log_step("Scope", paste(nrow(branch), "Branch Banking staff in scope for reskilling"))
log_step("Retirement triage", paste(sum(branch$retires_before_switchoff), "in-scope staff retire on/before", SWITCH_OFF_DATE))
cat("Role counts (in scope):\n"); print(count(branch, role, sort = TRUE))

# ---- 1b. Role skill requirements (targets) ---------------------------------------
skill_cols <- c("digital_literacy", "cbs_aptitude_score", "typing_data_accuracy", "ekyc_digital_onboarding",
                "aml_compliance_knowledge", "cybersecurity_awareness", "digital_sales_advisory",
                "process_automation_workflow", "data_analysis_excel", "customer_service_skills", "change_readiness")
req <- read_raw("role_skill_requirements") %>%
  mutate(role = std_role(role), target = num(target_score),
         priority = case_when(str_detect(str_to_lower(priority), "must")   ~ "Must-have",
                              str_detect(str_to_lower(priority), "should") ~ "Should-have",
                              str_detect(str_to_lower(priority), "nice")   ~ "Nice-to-have")) %>%
  select(role, skill, target, priority)
chk <- count(req, role)
log_step("Requirements", paste("role names unified to", n_distinct(req$role), "roles;", "'%' signs stripped; rows per role =", paste(unique(chk$n), collapse = "/")))
stopifnot(all(chk$n == 11))

# ---- 1c. Skills assessment --------------------------------------------------------
skills_raw <- read_raw("skills_assessment")
skills <- skills_raw %>%
  mutate(emp_id = clean_id(emp_id), assessment_date = mixed_date(assessment_date),
         assessment_mode = if_else(str_detect(str_to_lower(assessment_mode), "online|proctor"),
                                   "Online proctored", "Branch-based assisted"),
         across(c(all_of(skill_cols), legacy_system_proficiency), ~ in_range(num(.x), 0, 100)),
         self_rated_cbs_confidence   = in_range(num(self_rated_cbs_confidence), 1, 5),
         english_comfort_self_rating = in_range(num(english_comfort_self_rating), 1, 5)) %>%
  arrange(emp_id, desc(assessment_date)) %>%
  distinct(emp_id, .keep_all = TRUE)
bad_cells <- sum(is.na(select(skills, all_of(skill_cols)))) - sum(is.na(select(skills_raw, all_of(skill_cols))))
log_step("Skills", paste(nrow(skills_raw) - nrow(skills), "duplicate assessments dropped (latest kept); impossible scores (999, -5, text) set to NA"))

branch <- branch %>% left_join(skills, by = "emp_id")
branch <- branch %>% mutate(assessed = !is.na(assessment_date),
                            n_missing_skills = rowSums(is.na(across(all_of(skill_cols)))))
log_step("Coverage", paste(sum(!branch$assessed), "in-scope staff NOT assessed (",
                           round(100 * mean(!branch$assessed), 1), "%) - excluded from clustering, need a catch-up diagnostic"))

# keep assessed staff with >= 8 of 11 skills; fill remaining gaps with ROLE median
model_base <- branch %>% filter(assessed, n_missing_skills <= 3)
log_step("Coverage", paste(sum(branch$assessed & branch$n_missing_skills > 3), "assessed staff dropped (more than 3 skills missing)"))
model_base <- model_base %>%
  group_by(role) %>%
  mutate(across(c(all_of(skill_cols), legacy_system_proficiency),
                ~ if_else(is.na(.x), median(.x, na.rm = TRUE), .x))) %>%
  ungroup()
log_step("Imputation", "remaining missing skill scores filled with the role median (documented assumption)")
cat("Employees in the clustering sample:", nrow(model_base), "\n")

# ---- 1d. Training history ---------------------------------------------------------
train_raw <- read_raw("training_history")
train <- train_raw %>%
  mutate(emp_id = clean_id(emp_id),
         mode = case_when(str_detect(str_to_lower(mode), "class|in-person") ~ "Classroom",
                          str_detect(str_to_lower(mode), "virtual|vilt|webinar") ~ "Virtual instructor-led",
                          str_detect(str_to_lower(mode), "e-?learning|lms|self") ~ "E-learning",
                          str_detect(str_to_lower(mode), "ojt|on the job|on-the-job|sandbox") ~ "On-the-job / sandbox"),
         hours = in_range(num(hours), 1, 100),
         start_date = mixed_date(start_date),
         completed = to_flag(completed),
         post_test_score = in_range(num(post_test_score), 0, 100),
         feedback_rating = in_range(num(feedback_rating), 1, 5),
         cost_inr = num(cost_inr)) %>%
  distinct(record_id, .keep_all = TRUE)
log_step("Training", paste(nrow(train_raw) - nrow(train), "duplicate records removed; mode labels merged to 4; 'yes/Y/1' unified; Rs./comma stripped from cost; impossible hours/scores -> NA"))

# ---- 1e. Pilot certification ------------------------------------------------------
pilot_raw <- read_raw("pilot_certification")
pilot <- pilot_raw %>%
  mutate(emp_id = clean_id(emp_id), pilot_start_date = mixed_date(pilot_start_date),
         certified = to_flag(certified),
         cbs_training_hours     = in_range(num(cbs_training_hours), 0, 100),
         sandbox_practice_hours = in_range(num(sandbox_practice_hours), 0, 100),
         first_attempt_score    = in_range(num(first_attempt_score), 0, 100),
         attempts_used          = in_range(num(attempts_used), 1, 3),
         final_score            = in_range(num(final_score), 0, 100),
         days_to_certify        = num(days_to_certify),
         error_rate_first_30d_pct = num(error_rate_first_30d_pct),
         helpdesk_tickets_30d   = num(helpdesk_tickets_30d)) %>%
  distinct(emp_id, .keep_all = TRUE)
log_step("Pilot", paste(nrow(pilot_raw) - nrow(pilot), "duplicate rows removed; certified unified to 0/1; impossible hours/scores/attempts -> NA. days_to_certify & error rate are blank for people who failed: left as NA on purpose"))

cat("\nCLEANING LOG\n"); print(clean_log, n = Inf, width = 160)
write_csv(clean_log, file.path(OUT_DIR, "01_cleaning_log.csv"))

# ==============================================================================
# 2. SKILL GAP MEASUREMENT
# ==============================================================================
cat("\n===== 2. SKILL GAPS =====\n")
gaps_long <- model_base %>%
  select(emp_id, role, all_of(skill_cols)) %>%
  pivot_longer(all_of(skill_cols), names_to = "skill", values_to = "score") %>%
  left_join(req, by = c("role", "skill")) %>%
  mutate(gap = target - score,                  # positive = below target
         shortfall = pmax(gap, 0),              # only count shortfalls (being above target is not a gap)
         weight = case_when(priority == "Must-have" ~ 3, priority == "Should-have" ~ 2, TRUE ~ 1))

emp_gap <- gaps_long %>%
  group_by(emp_id) %>%
  summarise(total_shortfall    = sum(shortfall),
            weighted_shortfall = sum(shortfall * weight) / sum(weight),
            n_must_below       = sum(shortfall > 0 & priority == "Must-have"),
            .groups = "drop")

gap_wide <- gaps_long %>% select(emp_id, skill, shortfall) %>%
  pivot_wider(names_from = skill, values_from = shortfall, names_prefix = "gap_")

cat("Average shortfall (points) per skill, all in-scope assessed staff:\n")
skill_gap_overall <- gaps_long %>% group_by(skill) %>%
  summarise(avg_score = mean(score), avg_target = mean(target), avg_shortfall = mean(shortfall),
            pct_below_target = 100 * mean(shortfall > 0), .groups = "drop") %>% arrange(desc(avg_shortfall))
print(skill_gap_overall)
write_csv(skill_gap_overall, file.path(OUT_DIR, "02_skill_gap_overall.csv"))

p_gap <- ggplot(skill_gap_overall, aes(reorder(skill, avg_shortfall), avg_shortfall)) +
  geom_col(fill = "#2b5c8a") + coord_flip() +
  labs(title = "Average skill shortfall vs role target (points)", x = NULL, y = "Mean shortfall (target - score, floored at 0)") +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "02_skill_gap_overall.png"), p_gap, width = 8, height = 5, dpi = 200)

# ==============================================================================
# 3. K-MEANS CLUSTERING OF SKILL GAPS  (Technique 1)
# ==============================================================================
cat("\n===== 3. CLUSTERING =====\n")
cl_data <- gap_wide %>% arrange(emp_id)
X  <- cl_data %>% select(starts_with("gap_"))
Xs <- if (SCALE_GAPS) scale(X) else as.matrix(X)  # raw points: every skill is already on 0-100, so scaling would inflate low-variance skills
d  <- dist(Xs)

ks <- 2:8
k_eval <- map_dfr(ks, function(k) {
  km <- kmeans(Xs, centers = k, nstart = 25, iter.max = 100)
  tibble(k = k, tot_withinss = km$tot.withinss,
         avg_silhouette = mean(silhouette(km$cluster, d)[, 3]))
})
print(k_eval)
write_csv(k_eval, file.path(OUT_DIR, "03_choose_k.csv"))

# choose k: best silhouette between 3 and 6 clusters (fewer than 3 is not useful for a training plan; >6 is not manageable)
# NOTE: silhouette values of ~0.25-0.35 mean the groups OVERLAP (skills sit on a continuum, mainly one "digital readiness" axis).
#       So treat segments as practical training tiers, not natural clusters - say this in the report.
K <- if (!is.null(K_OVERRIDE)) K_OVERRIDE else k_eval %>% filter(k %in% 3:6) %>% slice_max(avg_silhouette, n = 1) %>% pull(k)
cat("Chosen number of clusters K =", K, "\n")

p_k <- k_eval %>% pivot_longer(c(tot_withinss, avg_silhouette)) %>%
  mutate(name = recode(name, tot_withinss = "Elbow: total within-cluster SS", avg_silhouette = "Average silhouette width")) %>%
  ggplot(aes(k, value)) + geom_line() + geom_point() + geom_vline(xintercept = K, linetype = 2, colour = "red") +
  facet_wrap(~name, scales = "free_y") + labs(title = "Choosing the number of clusters", x = "k", y = NULL) + theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "03_choose_k.png"), p_k, width = 9, height = 4, dpi = 200)

km <- kmeans(Xs, centers = K, nstart = 50, iter.max = 100)
# relabel clusters so that Segment 1 = smallest gap ... Segment K = biggest gap
ord <- cl_data %>% mutate(raw = km$cluster) %>% left_join(emp_gap, by = "emp_id") %>%
  group_by(raw) %>% summarise(m = mean(weighted_shortfall)) %>% arrange(m) %>% mutate(segment_no = row_number())
cl_data$segment_no <- ord$segment_no[match(km$cluster, ord$raw)]
cl_data$segment    <- paste0("Segment ", cl_data$segment_no)

# robustness check: hierarchical clustering (Ward) should give similar groups
hc <- hclust(d, method = "ward.D2"); hc_cut <- cutree(hc, K)
cat("Agreement with hierarchical (Ward) clustering (rows = k-means, cols = hclust):\n")
print(table(kmeans = cl_data$segment_no, hclust = hc_cut))
cat("Silhouette of final solution:", round(mean(silhouette(km$cluster, d)[, 3]), 3), "\n")

# PCA picture of segments
pc <- prcomp(Xs); pc_df <- as_tibble(pc$x[, 1:2]) %>% mutate(segment = cl_data$segment)
var_exp <- round(100 * summary(pc)$importance[2, 1:2], 1)
p_pca <- ggplot(pc_df, aes(PC1, PC2, colour = segment)) + geom_point(alpha = .5, size = 1) +
  labs(title = "Skill-gap segments (PCA view)", x = paste0("PC1 (", var_exp[1], "%)"), y = paste0("PC2 (", var_exp[2], "%)")) +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "03_segments_pca.png"), p_pca, width = 7, height = 5, dpi = 200)

# ---- 3b. profile the segments ----------------------------------------------------
seg <- model_base %>% inner_join(cl_data %>% select(emp_id, segment, segment_no), by = "emp_id") %>%
  left_join(emp_gap, by = "emp_id") %>%
  mutate(non_english = preferred_language != "English" & preferred_language != "Unknown",
         # self-confidence (1-5) vs measured CBS score (0-100): rates himself 4-5 but scores below 60
         overconfident = self_rated_cbs_confidence >= 4 & cbs_aptitude_score < 60)

gap_heat <- gaps_long %>% inner_join(cl_data %>% select(emp_id, segment), by = "emp_id") %>%
  group_by(segment, skill) %>% summarise(avg_shortfall = mean(shortfall), .groups = "drop")
write_csv(gap_heat, file.path(OUT_DIR, "03_segment_skill_gap_heatmap.csv"))
p_heat <- ggplot(gap_heat, aes(segment, reorder(skill, avg_shortfall), fill = avg_shortfall)) +
  geom_tile(colour = "white") + geom_text(aes(label = round(avg_shortfall, 0)), size = 3.2) +
  scale_fill_gradient(low = "#f7fbff", high = "#c0392b", name = "Mean\nshortfall") +
  labs(title = "Where each segment falls short (points below role target)", x = NULL, y = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "03_segment_heatmap.png"), p_heat, width = 8, height = 5.5, dpi = 200)

top_skills <- gap_heat %>% group_by(segment) %>% slice_max(avg_shortfall, n = 3) %>%
  summarise(top_gap_skills = paste(skill, collapse = ", "), .groups = "drop")

seg_summary <- seg %>% group_by(segment) %>%
  summarise(n = n(),
            pct_of_staff       = round(100 * n() / nrow(seg), 1),
            avg_weighted_gap   = round(mean(weighted_shortfall), 1),
            avg_must_have_below = round(mean(n_must_below), 1),
            cbs_aptitude_mean  = round(mean(cbs_aptitude_score), 1),
            legacy_proficiency = round(mean(legacy_system_proficiency), 1),
            pct_non_english    = round(100 * mean(non_english), 1),
            pct_rural_semiurban = round(100 * mean(branch_type %in% c("Rural", "Semi-urban"), na.rm = TRUE), 1),
            avg_age            = round(mean(age), 1),
            n_retire_before_switchoff = sum(retires_before_switchoff),
            pct_overconfident  = round(100 * mean(overconfident, na.rm = TRUE), 1),
            .groups = "drop") %>%
  left_join(top_skills, by = "segment")
cat("\nSEGMENT SUMMARY:\n"); print(seg_summary, width = 200)
write_csv(seg_summary, file.path(OUT_DIR, "03_segment_summary.csv"))

role_mix <- seg %>% count(segment, role) %>% group_by(segment) %>% mutate(pct = round(100 * n / sum(n), 1)) %>% ungroup()
write_csv(role_mix, file.path(OUT_DIR, "03_segment_role_mix.csv"))
cat("\nSegment x role (row %):\n"); print(seg %>% count(role, segment) %>% group_by(role) %>% mutate(pct = round(100 * n / sum(n))) %>%
                                          select(-n) %>% pivot_wider(names_from = segment, values_from = pct, values_fill = 0), width = 200)
cat("\nSegment x branch type (row %):\n"); print(seg %>% filter(!is.na(branch_type)) %>% count(branch_type, segment) %>% group_by(branch_type) %>%
                                                  mutate(pct = round(100 * n / sum(n))) %>% select(-n) %>% pivot_wider(names_from = segment, values_from = pct, values_fill = 0))

# self-rating vs measured score: overconfidence evidence
cat("\nCorrelation self-rated CBS confidence vs measured CBS aptitude:",
    round(cor(seg$self_rated_cbs_confidence, seg$cbs_aptitude_score, use = "complete.obs"), 2), "\n")

# ==============================================================================
# 4. TEXT MINING OF EMPLOYEE VOICE  (Technique 2)
# ==============================================================================
cat("\n===== 4. TEXT MINING =====\n")
fb <- read_raw("feedback_text") %>%
  mutate(emp_id = clean_id(emp_id), date = mixed_date(date),
         source = case_when(str_detect(str_to_lower(source), "ticket")          ~ "Pilot helpdesk ticket",
                            str_detect(str_to_lower(source), "survey|tna")      ~ "Training needs survey",
                            str_detect(str_to_lower(source), "manager|mgr")     ~ "Manager note",
                            TRUE                                                ~ "Course feedback"),
         text = str_squish(str_to_lower(text)),
         ticket_priority = case_when(str_to_lower(ticket_priority) %in% c("high", "p1")   ~ "High",
                                     str_to_lower(ticket_priority) %in% c("medium", "med", "p2") ~ "Medium",
                                     str_to_lower(ticket_priority) %in% c("low", "p3")    ~ "Low"),
         resolution_hours = in_range(num(resolution_hours), 0, 1000)) %>%
  filter(!is.na(text), str_length(text) > 3, text != "unknown", emp_id %in% branch$emp_id)
log_step("Text", paste(nrow(fb), "usable comments from in-scope staff; text lower-cased, trimmed; 4 source spellings unified"))
cat("Comments by source:\n"); print(count(fb, source, sort = TRUE))

voice   <- fb %>% filter(source != "Pilot helpdesk ticket")   # what people SAY about training / change
tickets <- fb %>% filter(source == "Pilot helpdesk ticket")   # what actually BREAKS in the pilot

# ---- 4a. word and phrase frequency -------------------------------------------------
stop_w <- c("the","a","an","and","or","to","of","in","on","for","is","are","we","i","my","our","it","this","that","with","at","be",
            "not","do","how","can","cannot","need","pls","help","us","have","has","was","were","you","your","as","but","so","from",
            "by","me","will","what","when","after","before","no","too","many","very","keep","get","getting","ke","hai","hain","ka",
            "ki","se","pe","mein","hum","liye","than","who","one","into","out","up","all","any","them","they","there","their","also","about","make","because","where",
            "means","more","some","just","here","would","should","every","really","each","unknown","bahut","hai")
tok <- voice %>% select(feedback_id, text) %>%
  mutate(word = str_split(str_replace_all(text, "[^a-z0-9 ]", " "), "\\s+")) %>% unnest(word) %>% filter(word != "") %>%
  group_by(feedback_id) %>% mutate(next_word = lead(word)) %>% ungroup()
top_words   <- tok %>% filter(!word %in% stop_w, str_length(word) > 2) %>% count(word, sort = TRUE)
top_bigrams <- tok %>% filter(!word %in% stop_w, !next_word %in% stop_w, !is.na(next_word)) %>%
  count(bigram = paste(word, next_word), sort = TRUE)
cat("\nTop 15 words:\n");   print(head(top_words, 15))
cat("\nTop 15 phrases:\n"); print(head(top_bigrams, 15))
write_csv(top_words,   file.path(OUT_DIR, "04_top_words.csv"))
write_csv(top_bigrams, file.path(OUT_DIR, "04_top_bigrams.csv"))
p_words <- head(top_words, 20) %>% ggplot(aes(reorder(word, n), n)) + geom_col(fill = "#2b5c8a") + coord_flip() +
  labs(title = "Most frequent words in employee voice", x = NULL, y = "Mentions") + theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "04_top_words.png"), p_words, width = 7, height = 5, dpi = 200)

# ---- 4b. theme dictionary (handles English + Hinglish keywords) ------------------------
themes <- c(
  "Language barrier"            = "hindi|local language|regional language|vernacular|english|trainer speaks fast",
  "No time / workload"          = "no time|time nahi|rush|peak h|staff shortage|leave the counter|conflicting messages about training dates",
  "Needs hands-on sandbox"      = "sandbox|hands-on|test environment|practice",
  "Content not role-relevant"   = "generic|gneric|not relevant|reading slides|case studies were not|theory sessions",
  "Fear of job loss / change"   = "redundan|replaced|job loss|our jobs|role changes|anxious|naukri|darr",
  "Poor communication"          = "timeline|conflicting messages|no one tells|nobody explained|no clear communication|not explained",
  "Legacy habits / new UI"      = "function keys|shortcuts|old terminal|too many menus|very different|purane|naya system|twice as long|navigation|screens",
  "Infrastructure / connectivity" = "power cut|slow network|network bahut slow|video chalte|connectivity|buffering|old computers|hang",
  "Basic digital skills"        = "basic computer|mouse|touch screen|email|attachments|typing speed|keyboard|online forms",
  "eKYC / digital onboarding"   = "ekyc|aadhaar|video kyc|digital onboarding|digital account|digital onboard",
  "Cyber / fraud awareness"     = "otp|phishing|fraud|data security|social engineering",
  "Digital sales / products"    = "upi|mobile banking|mobile app|cross-sell|digital sales|dgital sales|diital sales|investment|product training|demo",
  "Process automation / MIS"    = "reconciliation|macros|automation|mis report|dashboard|workflow|batch|gl posting|approval",
  "Wants advanced / mentoring"  = "mentor|advanced|apis|excited|happy to help|exposure"
)
theme_long <- map_dfr(names(themes), function(th)
  voice %>% filter(str_detect(text, themes[[th]])) %>% transmute(feedback_id, emp_id, source, theme = th))
coverage <- n_distinct(theme_long$feedback_id) / nrow(voice)
cat("\nShare of voice comments matched to at least one theme:", round(100 * coverage, 1), "%\n")
cat("Examples of UNMATCHED comments (refine the dictionary if needed):\n")
print(head(voice %>% filter(!feedback_id %in% theme_long$feedback_id) %>% distinct(text) %>% pull(text), 8))

theme_counts <- theme_long %>% count(theme, sort = TRUE) %>% mutate(pct_of_comments = round(100 * n / nrow(voice), 1))
cat("\nTheme frequency:\n"); print(theme_counts, n = Inf)
write_csv(theme_counts, file.path(OUT_DIR, "04_theme_counts.csv"))
p_theme <- ggplot(theme_counts, aes(reorder(theme, n), n)) + geom_col(fill = "#2b5c8a") + coord_flip() +
  labs(title = "What staff say: barriers and needs (theme frequency)", x = NULL, y = "Comments") + theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "04_theme_counts.png"), p_theme, width = 8, height = 5.5, dpi = 200)

# ---- 4c. link themes to segments (the 'clustering + text' integration) ---------------
voice_emp <- voice %>% distinct(emp_id) %>% inner_join(seg %>% select(emp_id, segment), by = "emp_id")
theme_seg <- theme_long %>% distinct(emp_id, theme) %>% inner_join(voice_emp, by = "emp_id") %>%
  count(segment, theme) %>% left_join(voice_emp %>% count(segment, name = "n_voice"), by = "segment") %>%
  mutate(pct_staff_mentioning = round(100 * n / n_voice, 1))
write_csv(theme_seg, file.path(OUT_DIR, "04_theme_by_segment.csv"))
p_ts <- ggplot(theme_seg, aes(segment, theme, fill = pct_staff_mentioning)) + geom_tile(colour = "white") +
  geom_text(aes(label = round(pct_staff_mentioning)), size = 3) +
  scale_fill_gradient(low = "#f7fbff", high = "#e67e22", name = "% of staff\nwho commented") +
  labs(title = "Themes by skill-gap segment", x = NULL, y = NULL) + theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "04_theme_by_segment.png"), p_ts, width = 8.5, height = 6, dpi = 200)

# language theme sanity check: do people who prefer a local language raise the language barrier more?
lang_chk <- voice_emp %>% inner_join(seg %>% select(emp_id, non_english), by = "emp_id") %>%
  left_join(theme_long %>% filter(theme == "Language barrier") %>% distinct(emp_id) %>% mutate(lang_theme = 1), by = "emp_id") %>%
  mutate(lang_theme = coalesce(lang_theme, 0))
cat("\nLanguage-barrier comments: non-English-preference staff vs English:\n")
print(lang_chk %>% group_by(non_english) %>% summarise(n = n(), pct_raising_language_barrier = round(100 * mean(lang_theme), 1)))

# ---- 4d. pilot helpdesk tickets: where does the new CBS break? -------------------------
ticket_mod <- tickets %>% group_by(ticket_module) %>%
  summarise(tickets = n(), pct_high_priority = round(100 * mean(ticket_priority == "High", na.rm = TRUE), 1),
            median_resolution_hrs = median(resolution_hours, na.rm = TRUE), .groups = "drop") %>% arrange(desc(tickets))
cat("\nPilot helpdesk tickets by CBS module:\n"); print(ticket_mod)
write_csv(ticket_mod, file.path(OUT_DIR, "04_ticket_modules.csv"))

# ==============================================================================
# 5. TRAINING HISTORY: WHAT HAS WORKED BEFORE?
# ==============================================================================
cat("\n===== 5. TRAINING HISTORY =====\n")
train_in <- train %>% filter(emp_id %in% branch$emp_id) %>% left_join(branch %>% select(emp_id, branch_type), by = "emp_id")
mode_perf <- train_in %>% filter(!is.na(mode)) %>% group_by(mode) %>%
  summarise(enrolments = n(), completion_rate = round(100 * mean(completed, na.rm = TRUE), 1),
            avg_post_test = round(mean(post_test_score, na.rm = TRUE), 1), avg_rating = round(mean(feedback_rating, na.rm = TRUE), 2),
            cost_per_learner_hour = round(median(cost_inr / hours, na.rm = TRUE), 0), .groups = "drop")
cat("Training mode performance:\n"); print(mode_perf)
write_csv(mode_perf, file.path(OUT_DIR, "05_mode_performance.csv"))

mode_branch <- train_in %>% filter(!is.na(mode), !is.na(branch_type)) %>% group_by(branch_type, mode) %>%
  summarise(n = n(), completion_rate = round(100 * mean(completed, na.rm = TRUE), 1), avg_post_test = round(mean(post_test_score, na.rm = TRUE), 1), .groups = "drop")
cat("\nCompletion rate by branch type x mode:\n"); print(mode_branch %>% select(-n, -avg_post_test) %>% pivot_wider(names_from = mode, values_from = completion_rate))
write_csv(mode_branch, file.path(OUT_DIR, "05_mode_by_branch_type.csv"))
p_mb <- ggplot(mode_branch, aes(branch_type, completion_rate, fill = mode)) + geom_col(position = "dodge") +
  labs(title = "Course completion rate by branch type and training mode", x = NULL, y = "Completion rate (%)", fill = NULL) + theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "05_mode_by_branch_type.png"), p_mb, width = 9, height = 5, dpi = 200)

# the best-completing mode for each branch type -> used in the learning plan
best_mode <- mode_branch %>% filter(n >= 30) %>% group_by(branch_type) %>% slice_max(completion_rate, n = 1, with_ties = FALSE) %>%
  select(branch_type, recommended_mode = mode)

# per-employee past training footprint
emp_train <- train_in %>% group_by(emp_id) %>%
  summarise(courses_done = sum(completed == 1, na.rm = TRUE), hours_done = sum(hours[completed == 1], na.rm = TRUE),
            cbs_courses_done = sum(completed == 1 & category == "CBS Transition", na.rm = TRUE), .groups = "drop")
seg <- seg %>% left_join(emp_train, by = "emp_id") %>% mutate(across(c(courses_done, hours_done, cbs_courses_done), ~ coalesce(.x, 0)))
cat("\nPast training by segment (average per person):\n")
print(seg %>% group_by(segment) %>% summarise(courses_done = round(mean(courses_done), 1), hours_done = round(mean(hours_done), 0), cbs_courses_done = round(mean(cbs_courses_done), 1)))

# ==============================================================================
# 6. PILOT CERTIFICATION MODEL - LOGISTIC REGRESSION  (Technique 3)
# ==============================================================================
cat("\n===== 6. PILOT LOGISTIC REGRESSION =====\n")
# DEPENDENT variable  : certified (1 = passed within 3 attempts, 0 = not)
# INDEPENDENT vars    : training hours, sandbox hours (effort) + baseline skills + language comfort + branch type + age
# NOT used as predictors: attempts_used, final_score, days_to_certify, error rate, tickets -> they happen AFTER the outcome (data leakage)
pm <- pilot %>% inner_join(seg %>% select(emp_id, segment, role, branch_type, age, preferred_language, non_english,
                                          cbs_aptitude_score, digital_literacy, typing_data_accuracy, legacy_system_proficiency,
                                          change_readiness, english_comfort_self_rating), by = "emp_id") %>%
  filter(!is.na(certified))
cat("Pilot staff matched to skills data:", nrow(pm), "of", nrow(pilot), " | certification rate:", round(100 * mean(pm$certified), 1), "%\n")
cat("Certification rate by branch type:\n"); print(pm %>% group_by(branch_type) %>% summarise(n = n(), cert_rate = round(100 * mean(certified), 1)))

# fill the few missing predictor values with the median (numeric) -- document it
num_pred <- c("cbs_training_hours", "sandbox_practice_hours", "cbs_aptitude_score", "digital_literacy", "typing_data_accuracy",
              "legacy_system_proficiency", "change_readiness", "english_comfort_self_rating", "age")
pm <- pm %>% mutate(across(all_of(num_pred), ~ if_else(is.na(.x), median(.x, na.rm = TRUE), .x)),
                    across(c(cbs_aptitude_score, digital_literacy, typing_data_accuracy, legacy_system_proficiency, change_readiness), ~ .x / 10),  # odds ratio per 10 points
                    non_english = as.integer(non_english),
                    branch_type = factor(branch_type, levels = c("Metro", "Urban", "Semi-urban", "Rural")))

f_model <- certified ~ cbs_training_hours + sandbox_practice_hours + cbs_aptitude_score + digital_literacy +
  typing_data_accuracy + legacy_system_proficiency + change_readiness + english_comfort_self_rating +
  non_english + branch_type + age

# train / test split to check the model generalises
idx   <- sample(seq_len(nrow(pm)), size = round(0.7 * nrow(pm)))
train_pm <- pm[idx, ]; test_pm <- pm[-idx, ]
m_train <- glm(f_model, data = train_pm, family = binomial)
test_prob <- predict(m_train, newdata = test_pm, type = "response")
roc_obj <- roc(test_pm$certified, test_prob, quiet = TRUE)
conf <- table(Actual = test_pm$certified, Predicted = as.integer(test_prob >= 0.5))
cat("\nHOLD-OUT TEST (30%): AUC =", round(auc(roc_obj), 3), "| accuracy =", round(sum(diag(conf)) / sum(conf), 3), "\n"); print(conf)
png(file.path(OUT_DIR, "06_roc_curve.png"), width = 1400, height = 1100, res = 200)
plot(roc_obj, main = paste0("ROC curve - pilot certification model (AUC = ", round(auc(roc_obj), 3), ")")); dev.off()

# final model on all pilot staff for interpretation
m_final <- glm(f_model, data = pm, family = binomial)
or_tbl <- tidy(m_final, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(term != "(Intercept)") %>%
  transmute(term, odds_ratio = round(estimate, 3), ci_low = round(conf.low, 3), ci_high = round(conf.high, 3),
            p_value = round(p.value, 4), significant = p.value < 0.05) %>% arrange(p_value)
cat("\nODDS RATIOS (skills per +10 points; hours per +1 hour):\n"); print(or_tbl, n = Inf)
write_csv(or_tbl, file.path(OUT_DIR, "06_odds_ratios.csv"))
cat("\nMcFadden pseudo-R2:", round(1 - m_final$deviance / m_final$null.deviance, 3), "\n")

p_or <- or_tbl %>% mutate(term = fct_reorder(term, odds_ratio)) %>%
  ggplot(aes(odds_ratio, term, colour = significant)) + geom_point(size = 2.5) +
  geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = .2) + geom_vline(xintercept = 1, linetype = 2) +
  scale_x_log10() + scale_colour_manual(values = c("grey60", "#c0392b")) +
  labs(title = "What drives certification? (odds ratios, log scale)", x = "Odds ratio (>1 helps, <1 hurts)", y = NULL) +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "06_odds_ratios.png"), p_or, width = 9, height = 5.5, dpi = 200)

# early-warning add-on: once the first exam score is known, how much better can we flag who will need extra help?
pm2 <- pm %>% filter(!is.na(first_attempt_score)) %>% mutate(first_attempt_score = first_attempt_score / 10)
m_early <- glm(update(f_model, . ~ . + first_attempt_score), data = pm2, family = binomial)
cat("AUC (in-sample) base model:", round(auc(roc(pm$certified, fitted(m_final), quiet = TRUE)), 3),
    "| with first-attempt score:", round(auc(roc(pm2$certified, fitted(m_early), quiet = TRUE)), 3), "\n")

# ---- 6b. SCENARIO ENGINE: how many hours does each segment need? ---------------------------
# score every in-scope assessed employee, then vary training / sandbox hours and see the predicted pass probability
score_df <- seg %>%
  transmute(emp_id, segment,
            cbs_aptitude_score = cbs_aptitude_score / 10, digital_literacy = digital_literacy / 10,
            typing_data_accuracy = typing_data_accuracy / 10, legacy_system_proficiency = legacy_system_proficiency / 10,
            change_readiness = change_readiness / 10,
            english_comfort_self_rating = coalesce(english_comfort_self_rating, median(english_comfort_self_rating, na.rm = TRUE)),
            non_english = as.integer(non_english),
            branch_type = factor(coalesce(branch_type, "Urban"), levels = levels(pm$branch_type)),
            age = age)
MIN_TRAIN_HOURS <- ceiling(quantile(pilot$cbs_training_hours, .25, na.rm = TRUE))   # do not recommend less than the dose most pilot staff received
tr_grid <- seq(MIN_TRAIN_HOURS, 30, by = 2)
sb_max  <- ceiling(quantile(pm$sandbox_practice_hours, .95) / 5) * 5
sb_grid <- seq(0, sb_max, by = 5)
scen <- expand_grid(cbs_training_hours = tr_grid, sandbox_practice_hours = sb_grid) %>%
  mutate(res = map2(cbs_training_hours, sandbox_practice_hours, function(h, s) {
    nd <- score_df %>% mutate(cbs_training_hours = h, sandbox_practice_hours = s)
    nd %>% mutate(p = predict(m_final, newdata = nd, type = "response")) %>% group_by(segment) %>% summarise(pass_prob = mean(p), .groups = "drop")
  })) %>% unnest(res) %>% mutate(total_hours = cbs_training_hours + sandbox_practice_hours)
write_csv(scen, file.path(OUT_DIR, "06_scenario_grid.csv"))

plan_hours <- scen %>% group_by(segment) %>%
  filter(pass_prob >= TARGET_CERT_PROB) %>% slice_min(total_hours, n = 1, with_ties = FALSE) %>% ungroup() %>%
  select(segment, rec_training_hours = cbs_training_hours, rec_sandbox_hours = sandbox_practice_hours, expected_pass_prob = pass_prob)
# segments that never reach the target inside the observed hour range get the maximum observed hours
missing_seg <- setdiff(unique(seg$segment), plan_hours$segment)
if (length(missing_seg) > 0) {
  plan_hours <- bind_rows(plan_hours, scen %>% filter(segment %in% missing_seg) %>% group_by(segment) %>% slice_max(pass_prob, n = 1, with_ties = FALSE) %>%
                            ungroup() %>% select(segment, rec_training_hours = cbs_training_hours, rec_sandbox_hours = sandbox_practice_hours, expected_pass_prob = pass_prob))
  cat("NOTE: these segments do not reach", TARGET_CERT_PROB, "within observed hours -> need extra support beyond hours:", paste(missing_seg, collapse = ", "), "\n")
}
plan_hours <- plan_hours %>% mutate(expected_pass_prob = round(expected_pass_prob, 2)) %>% arrange(segment)
cat("\nRECOMMENDED CBS PREP HOURS PER SEGMENT (smallest hours reaching", TARGET_CERT_PROB, "pass probability):\n"); print(plan_hours)

p_scen <- scen %>% filter(sandbox_practice_hours %in% c(0, 10, 20)) %>%
  ggplot(aes(cbs_training_hours, pass_prob, colour = segment)) + geom_line() + facet_wrap(~paste("Sandbox hours =", sandbox_practice_hours)) +
  geom_hline(yintercept = TARGET_CERT_PROB, linetype = 2) + scale_y_continuous(labels = scales::percent) +
  labs(title = "Predicted certification probability vs training hours", x = "CBS classroom/VILT hours", y = "Predicted pass probability") +
  theme_minimal(base_size = 12)
ggsave(file.path(OUT_DIR, "06_scenario_curves.png"), p_scen, width = 10, height = 4.5, dpi = 200)

# ==============================================================================
# 7. THE RESKILLING PLAN: ONE ROW PER EMPLOYEE + BUDGET
# ==============================================================================
cat("\n===== 7. RESKILLING PLAN =====\n")
module_map <- c(digital_literacy = "Digital Foundations", cbs_aptitude_score = "New CBS + Sandbox Practice",
                typing_data_accuracy = "Typing & Data Accuracy Drills", ekyc_digital_onboarding = "eKYC & Digital Onboarding",
                aml_compliance_knowledge = "AML / Compliance Refresher", cybersecurity_awareness = "Cybersecurity & Fraud Awareness",
                digital_sales_advisory = "Digital Sales & Product Advisory", process_automation_workflow = "Workflow Automation & Reconciliation",
                data_analysis_excel = "Excel & Data for Bankers", customer_service_skills = "Customer Service Excellence",
                change_readiness = "Change & Resilience")

top_mods <- gaps_long %>% mutate(w_short = shortfall * weight) %>% filter(shortfall > 0) %>%
  group_by(emp_id) %>% arrange(desc(w_short), .by_group = TRUE) %>% slice_head(n = 3) %>%
  summarise(priority_modules = paste(module_map[skill], collapse = " > "), .groups = "drop")

plan <- seg %>%
  left_join(top_mods, by = "emp_id") %>%
  left_join(best_mode, by = "branch_type") %>%
  left_join(plan_hours, by = "segment") %>%
  mutate(track = case_when(retires_before_switchoff ~ "Light-touch: retires before switch-off (buddy support, no full reskilling)",
                           TRUE ~ paste0("Full reskilling - ", segment)),
         delivery_language = if_else(non_english, preferred_language, "English"),
         priority_modules = coalesce(priority_modules, "None - at or above all targets")) %>%
  select(emp_id, role, branch_id, branch_type, branch_region, segment, track, weighted_shortfall, n_must_below,
         priority_modules, recommended_mode, delivery_language, rec_training_hours, rec_sandbox_hours, overconfident,
         retires_before_switchoff, retirement_date)
write_csv(plan, file.path(OUT_DIR, "07_employee_reskilling_plan.csv"))

# budget: hours x cost per learner-hour (from training history) - ASSUMPTION: classroom/VILT cost for CBS hours, OJT cost for sandbox
cph <- function(m) mode_perf %>% filter(mode == m) %>% pull(cost_per_learner_hour)
cost_cbs <- mean(c(cph("Classroom"), cph("Virtual instructor-led")), na.rm = TRUE)
cost_sbx <- cph("On-the-job / sandbox"); if (length(cost_sbx) == 0 || is.na(cost_sbx)) cost_sbx <- cost_cbs
budget <- plan %>% filter(!retires_before_switchoff) %>% group_by(segment) %>%
  summarise(staff = n(), rec_training_hours = first(rec_training_hours), rec_sandbox_hours = first(rec_sandbox_hours), .groups = "drop") %>%
  mutate(est_cost_inr = staff * (rec_training_hours * cost_cbs + rec_sandbox_hours * cost_sbx))
cat("Assumed cost per learner-hour: CBS training Rs", round(cost_cbs), "| sandbox Rs", round(cost_sbx), "\n")
print(budget); cat("TOTAL estimated CBS-prep cost: Rs", format(round(sum(budget$est_cost_inr)), big.mark = ","), "\n")
write_csv(budget, file.path(OUT_DIR, "07_budget_by_segment.csv"))

# final one-page segment playbook (merge everything for the report)
playbook <- seg_summary %>% left_join(plan_hours, by = "segment") %>% left_join(budget %>% select(segment, est_cost_inr), by = "segment")
write_csv(playbook, file.path(OUT_DIR, "07_segment_playbook.csv"))
cat("\nSEGMENT PLAYBOOK:\n"); print(playbook, width = 220)

cat("\nDONE. Open the 'outputs' folder: CSV tables for the report, PNG charts for the slides.\n")
