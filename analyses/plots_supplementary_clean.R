# =============================================================================
# TySp - Figures S1-S6 of the Supplementary Materials
#
# Sourced by analyses/analyses_exp1+2_clean.R, which provides exp and figDir.
# This file only defines the functions; they are called in the analysis script.
# Exp. 1: Figure S1 (accuracy excluding language and task errors),
#         Figure S3 (last-keypress RTs), Figure S4 (whole-word accuracy)
# Exp. 2: Figure S2 (including non-cognates),
#         Figure S5 (last-keypress RTs), Figure S6 (whole-word accuracy)
# =============================================================================

# Custom ggplot2 theme --------------
sm_theme <- theme_minimal() + theme(axis.title = element_text(face = "bold", colour = "black"),
                                    text = element_text(size=16, family="serif", colour = "black"),
                                    axis.line = element_line(colour = "black"),
                                    # remove the vertical grid lines
                                    panel.grid.major.x = element_blank(),
                                    legend.title = element_blank())

# Shorten condition labels, keeping the order of the conditions
short_cond <- function(x){
  factor(gsub("Type+", "T.+", x, fixed = T), levels = c("Type", "T.+Tongue-Tap", "T.+Speak"))
}

# Line plot of the means (meann, se) by condition and language transition, one panel per level of `panel`
line_plot <- function(dgr, panel, ylabel, lims){
  ggplot(dgr, aes(x = condition, y = meann, group = lang_rep, colour = lang_rep,
                  shape = lang_rep, linetype = lang_rep)) +
    geom_errorbar(aes(ymin = meann - se, ymax = meann + se), width = 0.3, linewidth = 0.3, color = "black") +
    geom_point(size = 2) +
    geom_line() +
    sm_theme +
    ylab(ylabel) +
    xlab("Condition") +
    scale_y_continuous(limits = lims) +
    facet_grid(cols = vars(.data[[panel]]))
}

# ------------ Figure S1 ------------------

# Accuracy (top) and switch costs (bottom) by condition and Levenshtein distance,
# with within-subject error bars, as in Figure 3 of the manuscript
plot_s1 <- function(d){

  d <- as.data.frame(d)
  d$condition <- short_cond(d$condition)

  # one mean per pp and cell
  dpp <- d %>%
    group_by(pp, condition, leven_dis, lang_rep) %>%
    summarise(meann = mean(acc_excl)) %>%
    as.data.frame()

  dgr <- Rmisc::summarySEwithin(dpp, measurevar = "meann",
                                withinvars = c("condition", "leven_dis", "lang_rep"), idvar = "pp")

  top <- line_plot(dgr, "leven_dis", "Accuracy [%]", c(75, 100))

  costs <- d %>%
    group_by(pp, condition, leven_dis, lang_rep) %>%
    summarise(meann = mean(acc_excl)) %>%
    pivot_wider(names_from = lang_rep, values_from = meann) %>%
    mutate(sw_costs = (`Language Repetition` - `Language Switch`)) %>%
    as.data.frame()

  plot_costs <- Rmisc::summarySEwithin(costs, measurevar = "sw_costs",
                                       withinvars = c("condition", "leven_dis"), idvar = "pp")

  bottom <- ggplot(plot_costs, aes(x = condition, y = sw_costs)) +
    geom_bar(stat = "identity") +
    geom_errorbar(aes(ymin = sw_costs - se, ymax = sw_costs + se), width = 0.3, linewidth = 0.3, color = "black") +
    sm_theme +
    xlab("Condition") +
    ylab("Switch Costs [%]") +
    coord_cartesian(ylim = c(-1, 10)) +
    facet_grid(cols = vars(leven_dis))

  png(paste0(figDir, "FigureS1_", exp, "_accuracy_excluding_language_task_errors.png"),
      width = 2300, height = 1800, res = 200)
  print(top / bottom)
  dev.off()
}

# ------------ Figure S2 ------------------

# gbl: one mean (meann) per participant and cell of the ANOVA including non-cognates.
# The error bars are within-subject standard errors computed across participants.
plot_s2 <- function(gbl, ylabel, name){

  gpp <- gbl %>%
    group_by(pp, cog_status, lang_rep, condition) %>%
    summarise(meann = mean(meann)) %>%
    as.data.frame()

  dgr <- Rmisc::summarySEwithin(gpp, measurevar = "meann",
                                withinvars = c("condition", "lang_rep", "cog_status"), idvar = "pp")
  dgr$condition <- factor(dgr$condition, levels = c("Type", "Type+Tongue-Tap", "Type+Speak"))

  p <- ggplot(dgr, aes(x = condition, y = meann, group = interaction(lang_rep, cog_status),
                       colour = lang_rep, shape = cog_status, linetype = cog_status)) +
    geom_errorbar(aes(ymin = meann - se, ymax = meann + se), width = 0.3, linewidth = 0.3,
                  color = "black", linetype = "solid") +
    geom_point(size = 2) +
    geom_line() +
    sm_theme +
    ylab(ylabel) +
    xlab("Condition")

  png(paste0(figDir, "FigureS2_", exp, "_", name, "_including_noncognates.png"),
      width = 2100, height = 900, res = 200)
  print(p)
  dev.off()
}

# ------------ Figures S3-S6 ------------------
# Means by condition, language and language transition.
# The error bars are within-subject standard errors computed across participants.
plot_whole_word <- function(d, dv, ylabel, lims, name){

  # one mean per pp and cell
  dpp <- as.data.frame(d) %>%
    mutate(condition = short_cond(condition)) %>%
    group_by(pp, condition, task, lang_rep) %>%
    summarise(meann = mean(.data[[dv]])) %>%
    as.data.frame()

  dgr <- Rmisc::summarySEwithin(dpp, measurevar = "meann",
                                withinvars = c("condition", "task", "lang_rep"), idvar = "pp")

  png(paste0(figDir, name, ".png"), width = 2100, height = 900, res = 200)
  print(line_plot(dgr, "task", ylabel, lims))
  dev.off()
}
