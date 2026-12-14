
script <- "stability_params"
source("local_full_setup.R")

turtle_data <- turtle_cluster_data[tick > 0 & 
                                     tick <= 201,] [, 
                                                    c(
                                                      "bi_happy", 
                                                      "bi_conflict",
                                                      "identity",
                                                      "study",
                                                      "dt_offset",
                                                      "conflict_range"
                                                    ):= .(
                                                      fifelse(unhappy == "true", 0, 1),
                                                      fifelse(conflicted == "true", 1, 0),
                                                      factor(identity, labels = c("Conservative", "Liberal")),
                                                      fifelse(sample <= 150, "Study 1", "Study 2"),
                                                      factor(dt_offset, levels = c(0,2.5,5), labels = c("No conservative dissimilarity\ntolerance penalty",
                                                                                                        "2.5 % conservative dissimilarity\ntolerance penalty",
                                                                                                        "5 % conservative dissimilarity\ntolerance penalty"
                                                                                                        )
                                                             ),
                                                      factor(conflict_range, levels = c(0,0.01,0.02,0.03), labels = c("No conflict\npossible",
                                                                                                                      "Conflict range:\n0.01",
                                                                                                                      "Conflict range:\n0.02",
                                                                                                                      "Conflict range:\n0.03"))
                                                    )
                                     ][,
                                       "study_identity" := factor(paste0(study, ": ", identity))
                                       ]
# rm(turtle_cluster_data); gc()

turtle_data_s1 <- turtle_data[study == "Study 1"] 
turtle_data_s2 <- turtle_data[study == "Study 2"] 

time_happy_plot_param_split_s1 <-
  turtle_data_s1 [, .(happy_sample_prop=sum(bi_happy)/.N), 
                  by = .(sample, conflict_range, dt_offset, tick, study_identity, study, identity)] |>
  ggplot(aes(y = happy_sample_prop, 
             x= tick,
             color = study_identity))+
  stat_summary(geom = "line", linewidth = m_line, fun = "mean", show.legend = TRUE)+
  geom_line(alpha = homog_alpha, linewidth = s_line + 0.1, aes(group = interaction(sample, study_identity)), show.legend = TRUE)+
  facet_grid(conflict_range~dt_offset)+
  scale_color_manual(values=s2_cols, drop = FALSE) +
  labs(title = "Study 1", 
       y = "Agent proportion", x = "Number of iterations", 
       color = "Agent political identity") +
  ylim(0,1)+
  x_time +
  base_theme 

time_happy_plot_param_split_s2 <-
  turtle_data_s2 [, .(happy_sample_prop=sum(bi_happy)/.N), 
                  by = .(sample, conflict_range, dt_offset, tick, study_identity, identity, study)] |>
  ggplot(aes(y = happy_sample_prop, 
             x= tick,
             color = study_identity))+
  stat_summary(geom = "line", linewidth = m_line, fun = "mean", show.legend = TRUE)+
  geom_line(alpha = homog_alpha, linewidth = s_line + 0.1, aes(group = interaction(sample, study_identity)), show.legend = TRUE)+
  facet_grid(conflict_range~dt_offset)+
  scale_color_manual(values=s2_cols, drop = FALSE) +
  labs(title = "Study 2", 
       y = "Agent proportion", x = "Number of iterations", 
       color = "Agent political identity") +
  ylim(0,1)+
  x_time +
  base_theme

(time_happy_plot_param_split_s1 / time_happy_plot_param_split_s2) + 
  plot_annotation(tag_levels = "A",
                  title = "Agent satisfaction over time by dissimilarity tolerance penalty and conflict range parameter settings") +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom",
        plot.tag = element_text(size = title),
        title = element_text(size = title),
        margins = unit(c(0,0,0,0), "cm"))

ggsave("s1_s2_stability_dt_offset_conflict_range.png",
       path = str_c(main_dir, "/figures"),
       width = 16, height = 20, units = "cm", dpi = 1200)
