# ==============================================================================
# Custom Function: generate_sca_plot
# Builds the exploratory specification curve plot (overall dz and task EMMs)
# ==============================================================================

generate_sca_plot <- function(final_results_clean) {
  
# 1. Prepare data (sorted by overall dz)
plot_data <- final_results_clean %>%
  drop_na(d_value) %>% 
  arrange(d_value) %>%
  mutate(spec_rank = row_number())

# 2. EMMs per task (long format)
plot_data_tasks <- plot_data %>%
  select(spec_rank, emm_flanker, emm_simon, emm_stroop) %>%
  pivot_longer(
    cols = c(emm_flanker, emm_simon, emm_stroop),
    names_to = "Task_Type",
    values_to = "emm_value"
  ) %>%
  mutate(Task_Type = recode(Task_Type, 
                            "emm_flanker" = "Flanker", 
                            "emm_simon" = "Simon", 
                            "emm_stroop" = "Stroop")) %>%
  drop_na(emm_value) 

# 3. Node order and labels
node_order <- c(
  "node7_trial_def",
  "node6_eligibility",
  "node1_trial_bounds",
  "node2_transform",
  "node3_within_subj_outlier",
  "node4_subj_acc",
  "node5_subj_rt",
  "node8_min_pe_trials"
)

# Node labels
node_names <- c(
  "node7_trial_def" = "trial definition",
  "node6_eligibility" = "trial restrictions",
  "node1_trial_bounds" = "RT-boundaries (Absolut)",
  "node2_transform" = "RT-transformation",
  "node3_within_subj_outlier" = "within-Subject outlier",
  "node4_subj_acc" = "exclusion: Subject-Accuracy",
  "node5_subj_rt" = "exclusion: Subject-RT",
  "node8_min_pe_trials" = "exclusion: min. Trials"
)

# Option labels
choice_names <- c(
  # Node 7 options
  "classic" = "classic",
  "robust_e1" = "robust",
  "extended_e2" = "extended (n = 2)",
  "extended_e3" = "extended (n = 3)",
  "matching" = "Matching (RT)",
  
  # Node 6 options
  "none" = "none",
  "target_correct_blank" = "correct target trials",
  "cex_sequence" = "CEX sequence",
  "ccec_strict" = "CCEC Sequence strict",
  
  # Recurring options (Nodes 1-5, 8)
  "yes" = "yes",
  "no" = "no",
  "log" = "log",
  "sd_3" = "\u00B1 3 SD",      
  "below_chance" = "\u2264 chance",
  "min_10" = "Min. 10 PE-Trials",
  "both" = "\u00B1 3 SD & \u2264 chance"
)

# 4. Dashboard data
dashboard_data <- plot_data %>% 
  select(spec_rank, starts_with("node")) %>% 
  pivot_longer(cols = starts_with("node"), names_to = "Decision_Node", values_to = "Choice") %>% 
  
  mutate(
    # keep node order
    Decision_Node = factor(Decision_Node, levels = node_order),
    
    # readable labels
    Clean_Node = recode(Decision_Node, !!!node_names),
    Choice = recode(Choice, !!!choice_names)
  ) %>%
  
  # Nodes with readable labels as factor
  mutate(
    Clean_Node = factor(Clean_Node, levels = unname(node_names[node_order]))
  ) %>%
  
  # Sort options within facets
  arrange(Decision_Node, Choice) %>%
  mutate(Choice = factor(Choice, levels = rev(unique(Choice))))


# 5. Top panel: specification curve
p_top <- ggplot() + 
  
  # Error bars: 95% CI of overall dz (background)
  geom_errorbar(data = plot_data, aes(x = spec_rank, ymin = ci_low, ymax = ci_high), 
                width = 0, color = "gray50", alpha = 0.4) + 
  
  # Task EMMs as colored points
  geom_point(data = plot_data_tasks, aes(x = spec_rank, y = emm_value, color = Task_Type), 
             size = 0.8, alpha = 0.8) + 
  
  # Overall dz as thin line (on top)
  geom_line(data = plot_data, aes(x = spec_rank, y = d_value), 
            color = "gray10", linewidth = 0.3, linetype = "solid") +
  
  # Baseline at zero
  geom_hline(yintercept = 0, color = "black", linewidth = 0.5) + 
  
  # Task colors
  scale_color_manual(values = c("Flanker" = "#e41a1c", "Simon" = "#377eb8", "Stroop" = "#4daf4a")) + 
  
  theme_classic() + 
  labs(y = "Estimated Marginal Mean (dz)", color = "Task Type") + 
  
  # Theme
  theme( 
    legend.position = "top",                             
    panel.background = element_rect(fill = "#CCDDEA", color = NA), 
    axis.title.x = element_blank(), 
    axis.text.x = element_blank(),  
    axis.ticks.x = element_blank(), 
    axis.line.x = element_blank(),  
    plot.margin = margin(b = 2)     
  )

# 6. Bottom panel: dashboard (chosen option per node)
p_bottom <- ggplot(dashboard_data, aes(x = spec_rank, y = Choice, color = Decision_Node)) + 
  
  # Points
  geom_point(shape = 16, size = 0.5, alpha = 0.5) + 
  
  # One facet per node; switch = "y" puts node labels on the left,
  # space = "free_y" scales facet height to the number of options
  facet_grid(Clean_Node ~ ., scales = "free_y", space = "free_y", switch = "y") +
  
  theme_classic() + 
  
  # Color palette
  scale_color_brewer(palette = "Dark2") +
  
  labs(x = "Specification (n)", y = "") + 
  theme( 
    legend.position = "none", 
    
    # Horizontal grid lines
    panel.grid.major.y = element_line(color = "gray95", linewidth = 0.5), 
    axis.text.y = element_text(size = 8, color = "black"), 
    
    # Facet labels (left)
    strip.placement = "outside",   # labels outside the axis
    strip.background = element_blank(),   # no grey strip background
    strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold", size = 8),   # horizontal, right-aligned text
    panel.spacing = unit(0.3, "lines"),   # space between nodes
    
    plot.margin = margin(t = 0) 
  )

# 7. Combine panels
final_sca_plot <- p_top / p_bottom + plot_layout(heights = c(1.2, 2)) 

return(final_sca_plot) 
}