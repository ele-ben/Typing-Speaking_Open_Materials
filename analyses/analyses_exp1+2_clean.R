# =============================================================================
# Co-activation of phonology and orthography in written language switching can increase between-language interference
#
# Analyses reported in the manuscript and in the Supplementary Materials (Experiments 1 and 2)
#
# Run the script once with exp = "Exp1" and once with exp = "Exp2".
# The working directory must be the project root folder. Run the script line by
# line, or with source(..., echo = TRUE), so that all results are printed.
# Figures 2-5 are produced by analyses/plots_manuscript_clean.R, sourced below.
# Figures S1-S6 are produced with analyses/plots_supplementary_clean.R, sourced below.
# Table S2 is computed in the section 'Language and typing skills'.
# =============================================================================

# ------------ Imports ------

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(patchwork)
library(afex)    # also attaches lme4


# ------------ Custom Functions ------------------

# group_my: mean, n and se of dv per combination of the grouping variables
group_my <- function(d, dv, ..., verbose = F){
  groupVar <- enquos(...)
  dv <- enquo(dv)
  colName <- paste0("mean", quo_name(dv))
  if (verbose){
    print(paste0("The generated column containing the means is called: ", colName))
  }
  d %>% dplyr::group_by(!!!groupVar) %>%
    dplyr::summarise(!!colName := mean(!!dv), n = n(), se := sd(!!dv)/sqrt(n))%>% dplyr::ungroup()
}

# function to get first letter of string
first_letter <- function(x){
  if (length(x) > 0){
    otpt = strsplit(x, "")[[1]][1]
  } else {
    otpt = ""
  }
  return(otpt)
}

# print a t-test with Cohen's dz computed from the t value, dz = t / sqrt(n)
# (Brysbaert, 2019; Lakens, 2013)
report_t <- function(tt, label){
  p <- ifelse(tt$p.value < .001, "p < .001", sprintf("p = %.3f", tt$p.value))
  cat(sprintf("%s: t(%g) = %.2f, %s, dz = %.2f\n", label, tt$parameter,
              tt$statistic, p, tt$statistic/sqrt(tt$parameter + 1)))
}

# ------------ Set relative paths -----------

# Suppress summarise info
options(dplyr.summarise.inform = FALSE)

figDir <- "figures//"
dir.create(figDir, showWarnings = FALSE)

# ----- Pick Experiment -----

exp = "Exp1"
#exp = "Exp2"

data_ready = paste0("data//", exp, "//ready//")

# Load data, prepare accuracy variables ---------------

# load dataset combining all pps
if (exp == "Exp1") {N="52"} else {N="55"}
dall <- read.csv2(paste0(data_ready, "tysp_", N, ".csv"))

# load LexTALE scores, language and typing skills, and similarity ratings (one row per pp)
participants <- read.csv2(paste0(data_ready, "participants_", exp, ".csv"), fileEncoding = "UTF-8")

if (exp == "Exp2"){

  # load stimuli file to get lev dist
  stimuli <- read.csv2("tables/exp2_TySp_stimuli.csv")

  dall$index <- 1:nrow(dall) # index column to sort original order

  dall1 <- merge(dall, stimuli %>% select(english, german, Lev_Distance)) %>%
    arrange(index) %>%
    rename(leven_dis = Lev_Distance)

  if(sum(dall1$stim  != dall$stim) == 0){
    # Remove index column used to sort after merge
    dall <- dall1 %>%  select(!index) %>%  as.data.frame()

  } else{
    print("mess with merge!")
  }
}

# Data prep
dall$leven_dis <- as.factor(dall$leven_dis)

if (exp == "Exp1"){
	# adjust pp number
	dall$pp <- ifelse(dall$pp == "Test3", "3", ifelse(dall$pp == "Test4", "4", dall$pp))
}

# Compute accuracy first keypress

# extract first letter from both input and correct, but capitalize input first
dall$entered_first <- sapply(toupper(dall$EnteredText), first_letter)
dall$correct_first <- sapply(dall$correct_resp, first_letter)
dall$Accuracy_first <- as.numeric(dall$correct_first == dall$entered_first)

# find which would be correct response in the wrong language
dall$other_lang <- ifelse(dall$task == "en", toupper(dall$german), toupper(dall$english)) # capitalize translations
dall$correct_in_other_lang <- as.numeric(toupper(dall$EnteredText) == dall$other_lang) # capitalize all input and check match

# Manually coded errors. 0 = wrong language;
# x = task error or research assistant could not hear

# Manually fix info in trials or blocks that are wrong based on research assistants' reports
if (exp == "Exp2"){
  # Research assistant reported that pp 29 did TyTT instead of Type in the first Type block
  dall[dall$pp == "29" & dall$block == 2, "error"] <- "x"

  # some errors coded as X instead of x
  dall[dall$error == "X" & !is.na(dall$error), "error"] <- "x"

  # some errors coded with the spoken word instead of 0 or x
  worderr <- unique(dall$error)
  worderr <- worderr[5:8]
  dall[dall$error %in% worderr & !is.na(dall$error), "error"] <- "x"

  # some errors coded with 1 instead of 0 or x, I assume this should be a task error x
  dall[dall$error == 1 & !is.na(dall$error), "error"] <- "x"
}

# classify error type
dall$error_type <- ifelse(is.na(dall$error) | dall$error == "", "correct",
                          ifelse(dall$error == "x", "task_error",
                                 ifelse(dall$error == 0, "wrong_lang_spoken", "not_recorded")))

# transform research-assistant-coded errors into a 0, 1 variable
dall$manual_coded_accuracy <- ifelse(dall$error_type == "correct", 1, 0)

# Determine trial by trial accuracy ----------------------

# Creates a variable that is 0 when word is correct in other language but wrong in current
dall$accurate_considering_other_lang <- ifelse(dall$Accuracy == 0 & # wrong input word
                                                 dall$correct_in_other_lang == 1, 0, 1) # but correct in other lang

# Accuracy that is 0 when either typed word in wrong language, wrong first keypress,
# or task or language failure
# This accuracy also used to exclude participants as preregistered
dall$accuracy_incl_failures <- (dall$accurate_considering_other_lang * # language error, or
                              dall$Accuracy_first * # first letter error, or
                              dall$manual_coded_accuracy) # failure to follow instructions

# indicate it as the variable for the analyses (and for creating post accuracy variable)
dall$accuracy_analyses_First <- dall$accuracy_incl_failures

# post error variable
dall$post_Accuracy <- lag(dall$accuracy_analyses_First)

# Post cognates
dall$lag_leven_dist <- lag(dall$leven_dis)

# ------------ Participant exclusions ------------

dge <- dall %>%
  group_by(pp) %>%
  summarise(mean_acc = mean(accuracy_incl_failures), mean_acc_full = mean(Accuracy)) %>%
  ungroup()

# remove pps with less than 70% accuracy--use accuracy_incl_failures, as per the prereg
dall <- dall[!dall$pp %in% (dge$pp[dge$mean_acc < 0.7]),]

if(exp == "Exp1"){
  # Clean data based on research assistant feedback ad other info
  dall <- dall[!dall$pp %in% c("11", # remove pp 11 who did not follow instructions
                               "12"),] # and pp 12 who has lower-than threshold lextale
}

# ------------ LexTALE ---------

ts <- participants[, c("pp", "lextale_german", "lextale_english")]

# remove pps not included in final dataset of dall
ts <- ts[ts$pp %in% unique(dall$pp),]

pps2rem <- ts[ts$lextale_german < 70 | ts$lextale_english < 50, "pp"]

# Keep only pps with lexTALE above threshold
ts <- ts %>% filter(! pp %in% pps2rem)
dall <- dall %>% filter(! pp %in% pps2rem)

# ------------ Word similarity ratings ---------------------

# rating of each word pair, from 1 = completely different to 7 = identical pronunciation
demo <- participants %>% select(pp, starts_with("similarity_")) %>%
  filter(pp %in% as.numeric(unique(dall$pp)))

# Non-cognates (only in Exp. 2) are not considered for the exclusions
noncog <- paste0("similarity_", c("arrow_Pfeil", "fork_Gabel", "witch_Hexe", "chain_Kette",
                                  "pear_Birne", "horse_Pferd", "bull_Stier", "chair_Stuhl"))
cog <- setdiff(names(demo), c("pp", noncog))

# Keep only pps with < 9 words rated as 7
demo$count.7 <- rowSums(demo[, cog] == 7, na.rm = T)
ppmore9 <- demo[demo$count.7 > 8, "pp"]
demo <- demo[!demo$pp %in% ppmore9,]
dall <- dall[!as.numeric(dall$pp) %in% ppmore9,]

# Mean similarity ratings per word pair in the final sample
report_ratings <- function(d, label){
  cm <- colMeans(d, na.rm = T)
  cat(label, ": mean =", round(mean(cm), 2), "\n")
  print(round(cm[cm == max(cm)], 2)) # most similar
  print(round(cm[cm == min(cm)], 2)) # most different
}

report_ratings(demo[,cog], "(Quasi)homographs")
if (exp == "Exp2") report_ratings(demo[,noncog], "Non-cognates")

cat("Sample size is N=", length(unique(dall$pp)), "\n")

# Keep only the final sample in the LexTALE data, too (homophone-rating exclusions)
ts <- ts[ts$pp %in% unique(dall$pp),]
cat("LexTALE data available for N=", nrow(ts), "\n")

# LexTALE descriptives (mean, sd, range)
summary(ts$lextale_german)
sd(ts$lextale_german)
summary(ts$lextale_english)
sd(ts$lextale_english)

# ------------ Age and gender ---------------

final_pps <- participants[participants$pp %in% as.numeric(unique(dall$pp)),]

summary(final_pps$age)
sd(final_pps$age, na.rm = T)
table(final_pps$gender, useNA = "ifany")

# ------------ Language and typing skills (Table S2) ---------------

# means per language (DE = German, EN = English) and of the typing questionnaire
print(round(colMeans(final_pps %>% select(matches("^(DE|EN)_(aoa$|prob|speaking|listening|reading)"),
                                       typing_age_started, typing_skill, typing_share_computer_vs_hand),
                     na.rm = T), 1))

# ------------ Typing speed test ---------------

# One row per participant and sentence, from the typing test done before the experiment
ty <- read.csv2(paste0("tables//", exp, "_typing_speed_results.csv"))

# Keep only pps in the final sample
ty <- ty[as.numeric(ty$pp) %in% as.numeric(unique(dall$pp)),]
cat("Typing speed data available for N=", length(unique(ty$pp)), "\n")

# divide both responses and correct sentences into lists of words
# transform everything in capital letters to make sure errors are not due to size
ans <- str_split(toupper(ty$sentence), " ")
resp <- str_split(toupper(ty$EnteredText), " ")

for (i in 1:length(ans)){
  ty$corr_words_count[i] <- sum(resp[[i]] %in% ans[[i]]) # count how many correct words in response
  ty$tot_words_count[i] <- length(ans[[i]])
}

# compute % correct words
ty$perc_corr <- ty$corr_words_count/ty$tot_words_count*100

# mean accuracy and total correctly typed words per pp per language (E = English, G = German)
tyg <- ty %>%
  group_by(pp, language) %>%
  summarise(mean_perc = mean(perc_corr), tot_corr = sum(corr_words_count)) %>%
  ungroup()

# descriptives across pps
tyg %>%
  group_by(language) %>%
  summarise(across(c(mean_perc, tot_corr), list(mean = mean, sd = sd, min = min, max = max))) %>%
  as.data.frame()

# same, without participants who did not type anything in one language (footnote, Exp. 1)
tyg %>%
  filter(tot_corr > 0) %>%
  group_by(language) %>%
  summarise(n = n(), across(c(mean_perc, tot_corr), list(mean = mean, sd = sd, min = min, max = max))) %>%
  as.data.frame()

# ------------ Improve data readability ---------------

dall$condition <- ifelse(dall$condition == "TySp", "Type+Speak",
                         ifelse(dall$condition == "TyTT", "Type+Tongue-Tap", dall$condition))
dall$condition <- factor(dall$condition, levels = c("Type", "Type+Tongue-Tap", "Type+Speak"))
dall$lang_rep <- ifelse(dall$lang_rep == "TRUE", "Language Repetition", "Language Switch")
dall$task <- ifelse(dall$task == "en", "L2", "L1")
dall$leven_dis <- ifelse(dall$leven_dis == 0, "Levenshtein Dist.= 0",
                         ifelse(dall$leven_dis == 1, "Levenshtein Dist.= 1", "Non-Cognate"))

# ------------ Data cleaning ---------------

# remove trials slower than 3 sd from each pp's mean
dall$great3sd <- 0

for (j in unique(dall$pp)){
  m <- mean(dall[dall$pp == j, "RT_Written_First"], na.rm = T)
  s <- sd(dall[dall$pp == j, "RT_Written_First"], na.rm = T)
  dall[dall$pp == j & dall$RT_Written_First > m+s*3, "great3sd"] <- 1
}

# frequency of removed trials (%)
sum(dall$great3sd == 1)/nrow(dall)*100 # slower than 3 sd
sum(dall$RT_Written_First < 100)/nrow(dall)*100 # faster than 100 ms

sum(dall$accuracy_analyses_First == 0)/nrow(dall)*100 # errors
sum(dall$post_Accuracy == 0 & dall$trial > 1, na.rm=T)/nrow(dall)*100 # post-errors

sum(dall$Accuracy_first == 0)/nrow(dall)*100 # wrong first letter
sum(dall$accurate_considering_other_lang == 0)/nrow(dall)*100 # word in the non-target language
sum(dall$error_type == "task_error")/nrow(dall)*100 # did not follow instructions
sum(dall$error_type == "wrong_lang_spoken")/nrow(dall)*100 # spoke in the wrong language

# Data cleaning for accuracy analyses:
# remove first trials, faster than 100 ms, slower than 3 sd, and post-error trials
de <- dall[dall$trial > 1 & dall$RT_Written_First > 100 & dall$great3sd == 0
           & dall$post_Accuracy == 1 # remove posterror trials
           ,]

if (exp == "Exp2"){
  # also remove non-cognates and post-non-cognates
  de <- de[de$leven_dis != "Non-Cognate" & de$lag_leven_dist != 5,]
}

# Remove errors from RTs analyses
drt <- de[de$accuracy_analyses_First == 1,]

# --------------------- ANOVA on RTs ------------------

# group data to have one mean per cell per pp
gbl <- group_my(drt, RT_Written_First, pp, task, leven_dis, lang_rep, condition)

aovnice <- aov_ez("pp", "meanRT_Written_First", gbl, within=c("task", "leven_dis", "lang_rep", "condition"),
               return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

aovnice

# Get means
group_my(gbl, meanRT_Written_First, lang_rep)
group_my(gbl, meanRT_Written_First, condition)
group_my(gbl, meanRT_Written_First, leven_dis)
group_my(gbl, meanRT_Written_First, task, leven_dis)

# Preregistred t-tests on conditions one against the other ----------------

gbl1 <- as.data.frame(group_my(drt, RT_Written_First, pp, condition))

# t test of Type versus Type+Speak
tt1 <- t.test(gbl1[gbl1$condition == "Type+Speak", "meanRT_Written_First"],
       gbl1[gbl1$condition == "Type", "meanRT_Written_First"], paired = T, var.equal = T, alternative = "g")
report_t(tt1, "Type+Speak vs Type")

# t test of Type versus Type+TT
tt2 <- t.test(gbl1[gbl1$condition == "Type+Tongue-Tap", "meanRT_Written_First"],
             gbl1[gbl1$condition == "Type", "meanRT_Written_First"], paired = T, var.equal = T, alternative = "g")
report_t(tt2, "Type+Tongue-Tap vs Type")

# t test of Type+Speak versus Type+TT
tt3 <- t.test(gbl1[gbl1$condition == "Type+Tongue-Tap", "meanRT_Written_First"],
       gbl1[gbl1$condition == "Type+Speak", "meanRT_Written_First"], paired = T, var.equal = T, alternative = "g")
report_t(tt3, "Type+Tongue-Tap vs Type+Speak")


# preregistred t-tests on switch costs across naming conditions ----------------

# Compute lang switch costs per pp per language trans x condition
gbl_sw_costs <- group_my(drt, RT_Written_First, pp, condition, lang_rep)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanRT_Written_First-lag(gbl_sw_costs$meanRT_Written_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

# mean switch costs
group_my(gbl_sw_costs,sw_costs, condition)

# t test on switch costs in Type+Speak vs Type
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"], paired = T, var.equal = T, alternative = "g")
report_t(tt1, "Switch costs Type+Speak vs Type")

# t test on switch costs in Type+Speak vs Type+Tongue-Tap
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T, alternative = "g")
report_t(tt2, "Switch costs Type+Speak vs Type+Tongue-Tap")

# t test on switch costs in Type vs Type+Tongue-Tap
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T, alternative = "g")
report_t(tt3, "Switch costs Type vs Type+Tongue-Tap")


# preregistred t-tests on switch costs against 0 ----------------

# t test on switch costs in Type vs 0
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt1, "Switch costs Type vs 0")

# t test on switch costs in Type+Speak vs 0
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt2, "Switch costs Type+Speak vs 0")

# t test on switch costs in Type+Tongue-Tap vs 0
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt3, "Switch costs Type+Tongue-Tap vs 0")


# preregistred t-tests on sw costs across condition and language ----------------
# preregistered insofar as the three-way interaction was significant (Exp. 1)

# Compute lang switch costs per pp per condition
gbl_sw_costs <- group_my(drt, RT_Written_First, pp, condition, task, lang_rep)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanRT_Written_First-lag(gbl_sw_costs$meanRT_Written_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

group_my(gbl_sw_costs, sw_costs, task, condition)

# t test on switch costs in Type+Speak vs Type in L1
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" & gbl_sw_costs$task == "L1",
                          "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type" & gbl_sw_costs$task == "L1",
                          "sw_costs"]
             , var.equal = T, paired = T, alternative = "g")
report_t(tt1, "L1 switch costs Type+Speak vs Type")

# t test on switch costs in Type+Speak vs Type+TT in L1
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" & gbl_sw_costs$task == "L1",
                          "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" & gbl_sw_costs$task == "L1",
                          "sw_costs"]
             , var.equal = T, paired = T, alternative = "g")
report_t(tt2, "L1 switch costs Type+Speak vs Type+Tongue-Tap")

# t test on switch costs in Type+Speak vs Type in L2
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" & gbl_sw_costs$task == "L2",
                          "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type" & gbl_sw_costs$task == "L2",
                          "sw_costs"]
             , var.equal = T, paired = T, alternative = "g")
report_t(tt3, "L2 switch costs Type+Speak vs Type")

# t test on switch costs in Type+Speak vs Type+TT in L2
tt4 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" & gbl_sw_costs$task == "L2",
                          "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" & gbl_sw_costs$task == "L2",
                          "sw_costs"]
             , var.equal = T, paired = T, alternative = "g")
report_t(tt4, "L2 switch costs Type+Speak vs Type+Tongue-Tap")


# Pre-registered t-tests on Levenshtein benefits across naming condition ----------------
# So one-tailed because of interaction with naming condition as per the preregistration

# Homographs benefits across condition
gbl_sw_costs <- group_my(drt, RT_Written_First, pp, condition, leven_dis)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanRT_Written_First-lag(gbl_sw_costs$meanRT_Written_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1",])

# get means
group_my(gbl_sw_costs, sw_costs, condition)

# t test on Homographs benefits in Type vs. TySp
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"]
                          , var.equal = T, paired = T, alternative = "g")
report_t(tt1, "Homograph benefits Type vs Type+Speak")

# t test on Homographs benefits in Type+Tongue-Tap vs. TySp
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"]
             , var.equal = T, paired = T, alternative = "g")
report_t(tt2, "Homograph benefits Type+Tongue-Tap vs Type+Speak")

# t test on Homographs benefits in Type+Tongue-Tap vs. Type
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"]
             , var.equal = T, paired = T, alternative = ifelse(exp == "Exp1", "l", "g"))
report_t(tt3, "Homograph benefits Type+Tongue-Tap vs Type")

# ----- Non prereg t-test on sw costs in LD=0 ----------

# Compute lang switch costs per pp per condition
gbl_sw_costs <- group_my(drt, RT_Written_First, pp, condition, leven_dis, lang_rep)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanRT_Written_First-lag(gbl_sw_costs$meanRT_Written_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

# t test on switch costs in Type in LD=0 , two tailed
tt <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"])
report_t(tt, "Homographs switch costs Type vs 0")

# t test on switch costs in Type+Tongue-Tap in LD=0 , two tailed
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"])
report_t(tt1, "Homographs switch costs Type+Tongue-Tap vs 0")

# --------- Non prereg model with phonological similarity ------------

if (exp == "Exp2"){

  # load stim that contain info about phono similarity
  stim <- read.csv2("tables/exp2_TySp_stimuli.csv")

  # join with data to attach the phono similarity column
  drt1 <- stim %>% select(english, Phonological_Similarity) %>% right_join(
    drt, by = c("english")
  ) %>% mutate(Phonological_Similarity = as.numeric(Phonological_Similarity))

} else if (exp == "Exp1"){

  stim <-  read.csv2("tables/targets_info+PHOR.csv")

  # join with data to attach the phono similarity column
  drt1 <- stim %>% select(English, Phonological_Distance) %>%
    mutate(english= tolower(English)) %>% right_join(
    drt, by = c("english")
  ) %>% mutate(Phonological_Similarity = as.numeric(Phonological_Distance)) %>%
    filter(!is.na(Phonological_Similarity))

}

# mixed model with phonological similarity as continuous predictor

# Set sum coding
set_effects_contrasts()

drt1$condition <- relevel(
  factor(drt1$condition),
  ref = "Type+Speak"
)

drt1$lang_rep <- relevel(
  factor(drt1$lang_rep),
  ref = "Language Repetition"
)

drt1$Phonological_Similarity_c <- scale(
  drt1$Phonological_Similarity,
  center = TRUE,
  scale = FALSE
)

lm2 <- lmer(RT_Written_First ~ lang_rep*condition*Phonological_Similarity_c +
              (1 | pp) +
              (1 | picture), data = drt1)
summary(lm2)

# t test on phonological similarity of LD=0 vs LD=1 words - two tailed
phgbl <- drt1 %>% select(picture, Phonological_Similarity, leven_dis) %>%
  mutate(Phonological_Similarity = as.numeric(Phonological_Similarity)) %>%
  distinct()

ld1 <- phgbl[phgbl$leven_dis == "Levenshtein Dist.= 1", "Phonological_Similarity"]
ld0 <- phgbl[phgbl$leven_dis == "Levenshtein Dist.= 0", "Phonological_Similarity"]

tt <- t.test(ld1, ld0, var.equal = T, alternative = "t")
tt

# independent groups of words, hence Cohen's d with pooled sd (not dz)
effectsize::cohens_d(ld1, ld0, pooled_sd = TRUE)

# --------------------- ANOVA on Accuracy ------------------

gbl <- group_my(de, accuracy_analyses_First, pp, task, leven_dis, lang_rep, condition)

aovnice <- aov_ez("pp", "meanaccuracy_analyses_First", gbl, within=c("task", "leven_dis", "lang_rep", "condition"),
                  return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

aovnice

# Get means
group_my(gbl, meanaccuracy_analyses_First, task)
group_my(gbl, meanaccuracy_analyses_First, leven_dis)
group_my(gbl, meanaccuracy_analyses_First, condition)
group_my(gbl, meanaccuracy_analyses_First, lang_rep)
group_my(gbl, meanaccuracy_analyses_First, task, leven_dis) %>% mutate(lag(meanmeanaccuracy_analyses_First)-meanmeanaccuracy_analyses_First)
group_my(gbl, meanaccuracy_analyses_First, condition, leven_dis) %>% mutate(lag(meanmeanaccuracy_analyses_First)-meanmeanaccuracy_analyses_First)
group_my(gbl, meanaccuracy_analyses_First, leven_dis, lang_rep) %>% mutate(lag(meanmeanaccuracy_analyses_First)-meanmeanaccuracy_analyses_First)


# Preregistred t-tests on conditions one against the other ----------------

gbl1 <- as.data.frame(group_my(de, accuracy_analyses_First, pp, condition))

# t test of Type versus Type+Speak
tt1 <- t.test(gbl1[gbl1$condition == "Type+Speak", "meanaccuracy_analyses_First"],
             gbl1[gbl1$condition == "Type", "meanaccuracy_analyses_First"], paired = T, var.equal = T, alternative = "l")
report_t(tt1, "Type+Speak vs Type")

# t test of Type versus Type+TT
tt2 <- t.test(gbl1[gbl1$condition == "Type+Tongue-Tap", "meanaccuracy_analyses_First"],
             gbl1[gbl1$condition == "Type", "meanaccuracy_analyses_First"], paired = T, var.equal = T, alternative = "l")
report_t(tt2, "Type+Tongue-Tap vs Type")

# t test of Type+Speak versus Type+TT
tt3 <- t.test(gbl1[gbl1$condition == "Type+Tongue-Tap", "meanaccuracy_analyses_First"],
             gbl1[gbl1$condition == "Type+Speak", "meanaccuracy_analyses_First"], paired = T, var.equal = T,
             alternative = ifelse(exp == "Exp1", "g", "l"))
report_t(tt3, "Type+Tongue-Tap vs Type+Speak")

# preregistred t-tests on switch costs across naming conditions ----------------

# Compute lang switch costs per pp per language trans x condition
gbl_sw_costs <- group_my(de, accuracy_analyses_First, pp, condition, lang_rep)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanaccuracy_analyses_First-lag(gbl_sw_costs$meanaccuracy_analyses_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])
gbl_sw_costs$sw_costs <- gbl_sw_costs$sw_costs*(-1) # reverse to have positive value when positive cost

group_my(gbl_sw_costs, sw_costs, condition)

# t test on switch costs in Type+Speak vs Type
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"], paired = T, var.equal = T, alternative = "g")
report_t(tt1, "Switch costs Type+Speak vs Type")

# t test on switch costs in Type+Speak vs Type+Tongue-Tap
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T, alternative = "g")
report_t(tt2, "Switch costs Type+Speak vs Type+Tongue-Tap")

# t test on switch costs in Type vs Type+Tongue-Tap
# one-tailed, in the direction of the observed means, as preregistered (greater in Exp. 1, less in Exp. 2)
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T,
             alternative = ifelse(exp == "Exp1", "g", "l"))
report_t(tt3, "Switch costs Type vs Type+Tongue-Tap")

# preregistred t-tests on switch costs against 0 ----------------

# t test on switch costs in Type vs 0
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt1, "Switch costs Type vs 0")

# t test on switch costs in Type+Speak vs 0
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt2, "Switch costs Type+Speak vs 0")

# t test on switch costs in Type+Tongue-Tap vs 0
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], var.equal = T, alternative = "g")
report_t(tt3, "Switch costs Type+Tongue-Tap vs 0")

# Pre-registered t-tests Levenshtein x switch costs x condition ----------------
# Because of three-way interaction of lev dist, lang rep and condition
# One-tailed because of interaction with naming condition

gbl_sw_costs <- group_my(de, accuracy_analyses_First, pp, condition, leven_dis, lang_rep)
gbl_sw_costs$sw_costs <- lag(gbl_sw_costs$meanaccuracy_analyses_First) - gbl_sw_costs$meanaccuracy_analyses_First
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

group_my(gbl_sw_costs, sw_costs, leven_dis, condition)

# t test on sw costs in TySp vs. Type in Lev = 0
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"]
             , var.equal = T, paired = T, alternative = "less")
report_t(tt1, "Homographs switch costs Type vs Type+Speak")

# t test on sw costs in TySp vs. Type in Lev = 1
tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"]
             , var.equal = T, paired = T, alternative = "less")
report_t(tt2, "Quasi-homographs switch costs Type vs Type+Speak")

# t test on sw costs in TySp vs. TyTT in Lev = 0
tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"]
             , var.equal = T, paired = T, alternative = "less")
report_t(tt3, "Homographs switch costs Type+Tongue-Tap vs Type+Speak")

# t test on sw costs in TySp vs. TyTT in Lev = 1
tt4 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"]
             , var.equal = T, paired = T, alternative = "less")
report_t(tt4, "Quasi-homographs switch costs Type+Tongue-Tap vs Type+Speak")

# Non Pre-registered t-tests on sw costs across both Levenshtein and language ----------------
# So two-tailed since no interaction with naming condition

gbl_sw_costs <- group_my(de, accuracy_analyses_First, pp, task, leven_dis, lang_rep)
gbl_sw_costs$sw_costs <- lag(gbl_sw_costs$meanaccuracy_analyses_First) - gbl_sw_costs$meanaccuracy_analyses_First
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

group_my(gbl_sw_costs, sw_costs, task, leven_dis)

# t test on sw costs in L1 quasi-homo vs homo
tt <- t.test(gbl_sw_costs[gbl_sw_costs$task == "L1" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$task == "L1" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"]
             , var.equal = T, paired = T, alternative = "two.sided")
report_t(tt, "L1 switch costs homographs vs quasi-homographs")

# t test on sw costs in L2 quasi-homo vs homo
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$task == "L2" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"],
             gbl_sw_costs[gbl_sw_costs$task == "L2" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 1", "sw_costs"]
             , var.equal = T, paired = T, alternative = "two.sided")
report_t(tt1, "L2 switch costs homographs vs quasi-homographs")

# ----- Non prereg t-test on sw costs in LD=0 ----------

# Compute lang switch costs per pp per condition
gbl_sw_costs <- group_my(de, accuracy_analyses_First, pp, condition, leven_dis, lang_rep)
gbl_sw_costs$sw_costs <- gbl_sw_costs$meanaccuracy_analyses_First-lag(gbl_sw_costs$meanaccuracy_analyses_First)
gbl_sw_costs <- as.data.frame(gbl_sw_costs[gbl_sw_costs$lang_rep == "Language Switch",])

# t test on switch costs in Type in LD=0 , two tailed
tt <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type" &
                            gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"])
report_t(tt, "Homographs switch costs Type vs 0")

# t test on switch costs in Type+Tongue-Tap in LD=0 , two tailed
tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap" &
                             gbl_sw_costs$leven_dis == "Levenshtein Dist.= 0", "sw_costs"])
report_t(tt1, "Homographs switch costs Type+Tongue-Tap vs 0")


# ------------- Figures 2-5 ---------------

# factors as text, so that conditions are plotted in alphabetical order
drt <- drt %>% mutate(across(where(is.factor), as.character))
de <- de %>% mutate(across(where(is.factor), as.character))

# make accuracy in %
de$accuracy_analyses_First <- de$accuracy_analyses_First*100

source("analyses/plots_manuscript_clean.R")


# --------- Exp. 2 only: exploratory analyses including non-cognates ------------

if (exp == "Exp2"){

  # Post-error trials are defined based on the first keypress, as in the main analyses

  dall$lang_rep <- as.factor(dall$lang_rep)
  dall$condition <- as.factor(dall$condition)
  dall$task <- as.factor(dall$task)

  # variable for cogn vs non cogn
  dall$cog_status <- ifelse(dall$leven_dis == "Non-Cognate", "Non-Cogn.", "Cogn.")
  dall$post_non_cog <- ifelse(dall$lag_leven_dist == 5, "Post Non-Cogn.", "Post Cogn.")

  # remove first trials, faster than 100, slower than 3 sd, and post-error
  # Do not remove non cognates and post-non-cognates
  de <- dall[dall$trial > 1 & dall$RT_Written_First > 100 & dall$great3sd == 0
             & dall$post_Accuracy == 1 # remove posterror trials
             & !is.na(dall$post_non_cog)
             ,]

  # Remove errors from RTs analyses
  drt <- de[de$accuracy_analyses_First == 1,]

  # anova RTs
  gbl <- drt %>%
    group_by(pp, task, cog_status, lang_rep, condition, post_non_cog) %>%
    summarise(meann = mean(RT_Written_First), n=n()) %>% # first by language
    group_by(pp, cog_status, lang_rep, condition, post_non_cog) %>%
    summarise(meann = mean(meann), n=n()) %>%
    filter(pp!=6) # one cell missing, dropped by anova anyway

  aovnice <- aov_ez("pp", "meann", gbl,
                    within=c("lang_rep", "condition", "cog_status", "post_non_cog"),
                    return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

  print(aovnice)

  print(group_my(gbl, meann, cog_status))
  print(group_my(gbl, meann, cog_status, lang_rep) %>% mutate(lag(meanmeann)-meanmeann))

  # t-tests on switch costs in non-cognates across naming conditions ----------------

  # Compute lang switch costs per pp per language trans x condition
  gbl_sw_costs <- gbl %>%
    filter(cog_status == "Non-Cogn.") %>% # only non cognates
    group_by(pp, condition, lang_rep) %>%
    summarise(meanrt = mean(meann)) %>%
    pivot_wider(names_from=lang_rep, values_from = meanrt) %>%
    mutate(sw_costs = `Language Switch` - `Language Repetition`) %>%
    as.data.frame()

  print(group_my(gbl_sw_costs, sw_costs, condition))

  # t test on switch costs in Type+Speak vs Type
  tt1 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
                gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"], paired = T, var.equal = T, alternative = "g")
  report_t(tt1, "Non-cognates switch costs Type+Speak vs Type")

  # t test on switch costs in Type+Speak vs Type+Tongue-Tap
  tt2 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type+Speak", "sw_costs"],
                gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T, alternative = "g")
  report_t(tt2, "Non-cognates switch costs Type+Speak vs Type+Tongue-Tap")

  # t test on switch costs in Type vs Type+Tongue-Tap
  tt3 <- t.test(gbl_sw_costs[gbl_sw_costs$condition == "Type", "sw_costs"],
                gbl_sw_costs[gbl_sw_costs$condition == "Type+Tongue-Tap", "sw_costs"], paired = T, var.equal = T, alternative = "g")
  report_t(tt3, "Non-cognates switch costs Type vs Type+Tongue-Tap")

  # anova accuracy
  gbl <- de %>%
    group_by(pp, task, cog_status, lang_rep, condition, post_non_cog) %>%
    summarise(meann = mean(accuracy_analyses_First), n=n()) %>% # first by language
    group_by(pp, cog_status, lang_rep, condition, post_non_cog) %>%
    summarise(meann = mean(meann), n=n()) %>%
    filter(pp!=6) # one cell missing, dropped by anova anyway

  aovnice <- aov_ez("pp", "meann", gbl,
                    within=c("lang_rep", "condition", "cog_status", "post_non_cog"),
                    return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

  print(aovnice)

  print(group_my(gbl, meann, cog_status))

  # switch costs by cognate status
  print(gbl %>%
    group_by(pp, cog_status, lang_rep) %>%
    summarise(meanacc = mean(meann)) %>%
    pivot_wider(names_from=lang_rep, values_from = meanacc) %>%
    mutate(sw_costs = `Language Switch` - `Language Repetition`) %>%
    group_by(cog_status) %>%
    summarise(mean(sw_costs)))

  # cognate benefits by condition
  print(gbl %>%
    group_by(pp, cog_status, condition) %>%
    summarise(meanacc = mean(meann)) %>%
    pivot_wider(names_from=cog_status, values_from = meanacc) %>%
    mutate(sw_costs = `Non-Cogn.` - `Cogn.`) %>%
    group_by(condition) %>%
    summarise(mean(sw_costs)))
}


# =============================================================================
# ----------- SUPPLEMENTARY MATERIALS --------------
#
# Table S1 lists the stimuli; Table S2 is computed above (Language and typing skills)
# Exp. 1: Table S3 and Figure S1, Table S5 and Figures S3-S4
# Exp. 2: Table S4 (= the two ANOVAs including non-cognates above) and Figure S2,
#         Table S6 and Figures S5-S6
# =============================================================================

source("analyses/plots_supplementary_clean.R") # functions for Figures S1-S6

# --- Exp. 1 only: first-keypress accuracy excluding language and task errors (preregistered) ---

if (exp == "Exp1"){

  # Accuracy based on first-keypress errors and on words typed in the wrong language only
  dall$acc_excl <- dall$Accuracy_first * dall$accurate_considering_other_lang
  dall$post_acc_excl <- lag(dall$acc_excl)

  # Same cleaning as in the main analyses, but trials in which participants spoke in the
  # wrong language or did not follow the instructions are removed
  de_excl <- dall[dall$trial > 1 & dall$RT_Written_First > 100 & dall$great3sd == 0
                  & dall$post_acc_excl == 1 # remove posterror trials
                  & dall$manual_coded_accuracy == 1 # remove language and task errors
                  ,]

  # number of language and task errors removed in this step, by condition
  print(table(dall[dall$trial > 1 & dall$RT_Written_First > 100 & dall$great3sd == 0
                   & dall$post_acc_excl == 1 & dall$manual_coded_accuracy == 0, "condition"]))

  # ANOVA (Table S3)
  gbl <- group_my(de_excl, acc_excl, pp, task, leven_dis, lang_rep, condition)

  aovnice <- aov_ez("pp", "meanacc_excl", gbl, within=c("task", "leven_dis", "lang_rep", "condition"),
                    return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

  print(aovnice)

  # Get means
  print(group_my(gbl, meanacc_excl, task))
  print(group_my(gbl, meanacc_excl, condition))
  print(group_my(gbl, meanacc_excl, lang_rep))
  print(group_my(gbl, meanacc_excl, leven_dis))
  print(group_my(gbl, meanacc_excl, condition, leven_dis) %>% mutate(benefit = lag(meanmeanacc_excl)-meanmeanacc_excl))

  # Follow-up t-tests on switch costs. All two-tailed, because the pattern across naming
  # conditions is opposite to the preregistered (one-tailed) prediction

  # --- Language transition x condition

  sw <- group_my(de_excl, acc_excl, pp, condition, lang_rep)
  sw$sw_costs <- (lag(sw$meanacc_excl) - sw$meanacc_excl)*100 # positive value = cost
  sw <- as.data.frame(sw[sw$lang_rep == "Language Switch",])

  print(group_my(sw, sw_costs, condition))

  # compare the switch costs of two conditions
  compare_costs <- function(d, cond1, cond2, label = ""){
    tt <- t.test(d[d$condition == cond1, "sw_costs"], d[d$condition == cond2, "sw_costs"], paired = T)
    report_t(tt, paste0(label, "Switch costs ", cond1, " vs ", cond2))
  }

  compare_costs(sw, "Type+Speak", "Type")
  compare_costs(sw, "Type+Speak", "Type+Tongue-Tap")
  compare_costs(sw, "Type", "Type+Tongue-Tap")

  # switch costs against 0
  for (cond in levels(dall$condition)){
    report_t(t.test(sw[sw$condition == cond, "sw_costs"]), paste("Switch costs", cond, "vs 0"))
  }

  # --- Levenshtein distance x language transition

  sw <- group_my(de_excl, acc_excl, pp, leven_dis, lang_rep)
  sw$sw_costs <- (lag(sw$meanacc_excl) - sw$meanacc_excl)*100
  print(group_my(sw[sw$lang_rep == "Language Switch",], sw_costs, leven_dis))

  # --- Levenshtein distance x language transition x condition

  sw <- group_my(de_excl, acc_excl, pp, condition, leven_dis, lang_rep)
  sw$sw_costs <- (lag(sw$meanacc_excl) - sw$meanacc_excl)*100
  sw <- as.data.frame(sw[sw$lang_rep == "Language Switch",])

  print(group_my(sw, sw_costs, leven_dis, condition))

  for (lev in unique(sw$leven_dis)){
    compare_costs(sw[sw$leven_dis == lev,], "Type+Speak", "Type", paste0(lev, ": "))
    compare_costs(sw[sw$leven_dis == lev,], "Type+Speak", "Type+Tongue-Tap", paste0(lev, ": "))
  }

  # --- Language x Levenshtein distance x language transition

  sw <- group_my(de_excl, acc_excl, pp, task, leven_dis, lang_rep)
  sw$sw_costs <- (lag(sw$meanacc_excl) - sw$meanacc_excl)*100
  sw <- as.data.frame(sw[sw$lang_rep == "Language Switch",])

  print(group_my(sw, sw_costs, task, leven_dis))

  for (lang in c("L1", "L2")){
    tt <- t.test(sw[sw$task == lang & sw$leven_dis == "Levenshtein Dist.= 1", "sw_costs"],
                 sw[sw$task == lang & sw$leven_dis == "Levenshtein Dist.= 0", "sw_costs"], paired = T)
    report_t(tt, paste(lang, "switch costs quasi-homographs vs homographs"))
  }

  # Figure S1
  de_excl$acc_excl <- de_excl$acc_excl*100
  plot_s1(de_excl)
}

# --- Exp. 2 only: figure of the analyses including non-cognates ---

if (exp == "Exp2"){
  
  # make accuracy in %
  de$accuracy_analyses_First <- de$accuracy_analyses_First*100

  # one mean per cell per pp, averaged across languages, as in the ANOVAs (Table S4)
  cell_means <- function(d, dv){
    d %>%
      group_by(pp, task, cog_status, lang_rep, condition, post_non_cog) %>%
      summarise(meann = mean({{dv}})) %>%
      group_by(pp, cog_status, lang_rep, condition, post_non_cog) %>%
      summarise(meann = mean(meann)) %>%
      filter(pp != 6) # one cell missing, dropped by anova anyway
  }

  # Figure S2
  plot_s2(cell_means(drt, RT_Written_First), "RTs First Keypr. [ms]", "RT")
  plot_s2(cell_means(de, accuracy_analyses_First), "Accuracy First Keypr. [%]", "accuracy")
}

# --- Both experiments: last-keypress RTs and whole-word accuracy ---

# remove trials faster or slower than 3 sd from each pp's mean
dall$great_less3sd <- 0

for (j in unique(dall$pp)){
  m <- mean(dall[dall$pp == j, "RT_Written_FullWord"], na.rm = T)
  s <- sd(dall[dall$pp == j, "RT_Written_FullWord"], na.rm = T)
  dall[dall$pp == j & (dall$RT_Written_FullWord > m+s*3 | dall$RT_Written_FullWord < m-s*3), "great_less3sd"] <- 1
}

# Accuracy that is 0 with an error in any letter, or a language or task error
dall$accuracy_FullWord <- dall$accurate_considering_other_lang * dall$Accuracy * dall$manual_coded_accuracy

# post-error trials are defined based on the whole word, too
dall$post_accuracy_FullWord <- lag(dall$accuracy_FullWord)

de_full <- dall[dall$trial > 1 & dall$great_less3sd == 0
                & dall$post_accuracy_FullWord == 1 # remove posterror trials
                ,]

if (exp == "Exp2"){
  # also remove non-cognates and post-non-cognates
  de_full <- de_full[de_full$leven_dis != "Non-Cognate" & de_full$lag_leven_dist != 5,]
}

# Remove errors from RTs analyses
drt_full <- de_full[de_full$accuracy_FullWord == 1,]

# ANOVA on last-keypress RTs (Table S5 in Exp. 1, Table S6 in Exp. 2)
gbl <- group_my(drt_full, RT_Written_FullWord, pp, task, leven_dis, lang_rep, condition)

aovnice <- aov_ez("pp", "meanRT_Written_FullWord", gbl, within=c("task", "leven_dis", "lang_rep", "condition"),
                  return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

aovnice

# ANOVA on whole-word accuracy (Table S5 in Exp. 1, Table S6 in Exp. 2)
gbl <- group_my(de_full, accuracy_FullWord, pp, task, leven_dis, lang_rep, condition)

aovnice <- aov_ez("pp", "meanaccuracy_FullWord", gbl, within=c("task", "leven_dis", "lang_rep", "condition"),
                  return="nice", anova_table = list(es = c("pes", "ges")), fun_aggregate = mean, include_aov = T)

aovnice

# make accuracy in %
de_full$accuracy_FullWord <- de_full$accuracy_FullWord*100

# Figures S3 (RTs) and S4 (accuracy) in Exp. 1, S5 and S6 in Exp. 2
plot_whole_word(drt_full, "RT_Written_FullWord", "Reaction Times Last Keypress [ms]", c(1500, 2500),
                paste0(ifelse(exp == "Exp1", "FigureS3_", "FigureS5_"), exp, "_RT_last_keypress"))
plot_whole_word(de_full, "accuracy_FullWord", "Accuracy Full Word %", c(75, 100),
                paste0(ifelse(exp == "Exp1", "FigureS4_", "FigureS6_"), exp, "_accuracy_whole_word"))
