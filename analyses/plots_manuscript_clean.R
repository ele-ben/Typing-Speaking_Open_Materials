# =============================================================================
# TySp - Figures 2-5 of the manuscript
#
# Sourced by analyses/analyses_exp1+2_clean.R, which provides the cleaned
# datasets (de = accuracy, drt = RTs), exp and figDir.
# Exp. 1: Figure 2 (RTs) and Figure 3 (accuracy)
# Exp. 2: Figure 4 (RTs) and Figure 5 (accuracy)
# =============================================================================

# Custom ggplot2 theme --------------
my_theme <- theme_minimal() + theme(axis.title = element_text(face = "bold", colour = "black"),
                                    text = element_text(size=18, family="serif", colour = "black"),
                                    axis.text = element_text(size=14, family="serif"),
                                    axis.line = element_line(colour = "black"),
                                    # remove the vertical grid lines
                                    panel.grid.major.x = element_blank()
)

# ------------ Plots ------------------

for (i in c(1,2)){

  # Group line plots -------------------------

  dv <- c("accuracy_analyses_First", "RT_Written_First")
  lims <- list(c(75, 100), c(875, 1200))
  pd = position_dodge(0)
  ylabel = c("Accuracy [%]", "Reaction Times First Keypress [ms]")

  dataa <- list(de, drt)[[i]]

  # Shorten conditions labels
  dataa$condition <- gsub("Type+", "T.+", dataa$condition, fixed = T)

  # plot raw performance as a function of language and condition
  # first one mean per pp and cell, then within-subject error bars across pps
  dpp <- dataa %>%
    group_by(pp, condition, task, lang_rep) %>%
    dplyr::summarise(meann = mean(!!sym(dv[i]))) %>%
    as.data.frame()

  dgr <- Rmisc::summarySEwithin(dpp, measurevar = "meann",
                                withinvars = c("condition", "task", "lang_rep"), idvar = "pp")

  figure1_top <- ggplot(dgr, aes(x = condition, y = meann,
                           group = lang_rep, colour = lang_rep, shape = lang_rep, linetype = lang_rep)) +
    geom_errorbar(aes(ymin  = meann - se, ymax  = meann + se), width = 0.3, linewidth  = 0.3,
                  position = pd, color = "black") +
    geom_point(size  = 2)+
    geom_line()+
    my_theme +
    theme(legend.title=element_blank())+
    ylab(ylabel[i])+
    xlab("Condition")+
    scale_y_continuous(limits = lims[[i]])+
    facet_grid(cols = vars(task))

  # plot raw performance as a function of language transition, condition and Levenshtein distance
  # first one mean per pp and cell, then within-subject error bars across pps
  dpp <- dataa %>%
    group_by(pp, condition, leven_dis, lang_rep) %>%
    dplyr::summarise(meann = mean(!!sym(dv[i]))) %>%
    as.data.frame()

  dgr <- Rmisc::summarySEwithin(dpp, measurevar = "meann",
                                withinvars = c("condition", "leven_dis", "lang_rep"), idvar = "pp")

  fig2_top <- ggplot(dgr, aes(x = condition, y = meann,
                           group =lang_rep, colour = lang_rep,
                           shape = lang_rep, linetype = lang_rep)) +
    geom_errorbar(aes(ymin  = meann - se, ymax  = meann + se), width = 0.3, linewidth=0.3,
                  position = pd, color = "black") +
    geom_point(size  = 2)+
    geom_line()+
    my_theme +
    theme(legend.title=element_blank())+
    ylab(ylabel[i])+
    xlab("Condition")+
    scale_y_continuous(limits = lims[[i]])+
    facet_grid(cols = vars(leven_dis))

  # Plot language switch costs (bar plots) ----------------------------

  pd1 = position_dodge(0.7)

  lims <- list(c(-1, 10), c(0, 150))
  ylabel = c("Switch Costs [%]",  "Switch Costs [ms]")

  # Compute lang switch costs per pp per condition and Levenshtein level
  gbl_sw_costs <- dataa %>%
    group_by(pp, condition, leven_dis, lang_rep) %>%
    dplyr::summarise(meann = mean(!!sym(dv[i]))) %>%
    tidyr::pivot_wider(id_cols = c(pp, condition, leven_dis), names_from = lang_rep, values_from = meann) %>%
    mutate(sw_costs = `Language Switch` - `Language Repetition` ) %>%
    ungroup()

  if (dv [i]== "accuracy_analyses_First"){ # for accuracy analyses only, make the costs positive
    gbl_sw_costs$sw_costs <- gbl_sw_costs$sw_costs *(-1)
  }

  # within-subject error bars
  plot_costs <- Rmisc::summarySEwithin(gbl_sw_costs, measurevar= "sw_costs",
                                         withinvars = c("condition", "leven_dis"), idvar = "pp")

  fig2_bottom <- ggplot(plot_costs, aes(x = condition, y = sw_costs)) +
    geom_bar(stat = "identity", position = pd1)+
    geom_errorbar(aes(ymin  = sw_costs - se, ymax  = sw_costs + se),
                  width = 0.3, linewidth=0.3, position = pd1, color = "black") +
    my_theme +
    theme(legend.title=element_blank())+
    xlab("Condition")+
    coord_cartesian(ylim=lims[[i]])+
    ylab(ylabel[i])+
    facet_grid(cols = vars(leven_dis))

  # Compute lang switch costs per pp per condition and Language level
  gbl_sw_costs <- dataa %>%
    group_by(pp, condition, task, lang_rep) %>%
    dplyr::summarise(meann = mean(!!sym(dv[i]))) %>%
    tidyr::pivot_wider(id_cols = c(pp, condition, task), names_from = lang_rep, values_from = meann) %>%
    mutate(sw_costs = `Language Switch` - `Language Repetition` ) %>%
    ungroup()

  if (dv [i]== "accuracy_analyses_First"){ # for accuracy analyses only, make the costs positive
    gbl_sw_costs$sw_costs <- gbl_sw_costs$sw_costs *(-1)
  }

  # within-subject error bars
  plot_costs <- Rmisc::summarySEwithin(gbl_sw_costs, measurevar= "sw_costs",
                                       withinvars = c("condition", "task"), idvar = "pp")

  figure1_bottom <- ggplot(plot_costs, aes(x = condition, y = sw_costs)) +
    geom_bar(stat = "identity", position = pd1)+
    geom_errorbar(aes(ymin  = sw_costs - se, ymax  = sw_costs + se),
                  width = 0.3, linewidth=0.3, position = pd1, color = "black") +
    my_theme +
    theme(legend.title=element_blank())+
    xlab("Condition")+
    coord_cartesian(ylim=lims[[i]])+
    ylab(ylabel[i])+
    facet_grid(cols = vars(task))

  # ------------- Combined 4-panel figure for manuscript ----------------

  figure1_top <- figure1_top + theme(legend.position="none")

  fig2_top <- fig2_top+ ylab(NULL)  +
    theme(legend.position = "inside", legend.position.inside = c(0.8,0.1))

  fig2_bottom <- fig2_bottom+ ylab(NULL)

  png(paste0(figDir, exp, "_",  dv[i], "_4_figs.png"), width = 3000, height = 1800, res = 200)
  print((figure1_top | fig2_top) / (figure1_bottom | fig2_bottom))
  dev.off()

}
