## -----------------------------------------------------------------------------
## Presentation, slide 8: crude vs DAG-adjusted vs over-adjusted estimate of
## environmental concern (ENV, exposure) -> car km per year (outcome).
##
## Run AFTER TPM_4_causal_inference.R, in the same R session: it reuses
## sem_subset, env_items_used, x_vars, estimator, car_sem.fit and out_dir.
## Only aggregated estimates are written (CSV + figure).
##
##   M1  crude:            car km ~ ENV
##   M2  DAG-adjusted:     + all confounders (sociodemographics + residential location)
##                         -> total effect of ENV
##   M2b alternative DAG:  residential location treated as a mediator
##                         (residential self-selection: ENV -> where people live),
##                         so it is NOT adjusted for
##   M3  over-adjusted:    + mediators (cars in household, GA) -> only the direct
##                         effect is left (= ENV -> car km path of the full SEM)
## -----------------------------------------------------------------------------

meas <- paste0("ENV =~ ", paste(env_items_used, collapse = " + "))
adj_model <- function(adj) {
  paste(meas,
        if (length(adj) > 0) paste0("ENV ~ ", paste(adj, collapse = " + ")) else "",
        paste0("car_km ~ ", paste(c("ENV", adj), collapse = " + ")),
        sep = "\n")
}
beta_env <- function(fit, label, covariates) {
  s <- standardizedSolution(fit) %>% filter(op == "~", lhs == "car_km", rhs == "ENV")
  data.frame(model = label, covariates = covariates, beta = s$est.std,
             ci_lower = s$ci.lower, ci_upper = s$ci.upper, p = s$pvalue,
             n = lavInspect(fit, "nobs"))
}
location_vars <- intersect(c("house", "cs_local"), x_vars)
socio_vars    <- setdiff(x_vars, location_vars)

fit_m1  <- sem(adj_model(character(0)), data = sem_subset, estimator = estimator)
fit_m2  <- sem(adj_model(x_vars),       data = sem_subset, estimator = estimator)
fit_m2b <- sem(adj_model(socio_vars),   data = sem_subset, estimator = estimator)

slide8 <- rbind(
  beta_env(fit_m1,  "M1 crude", "ENV only"),
  beta_env(fit_m2,  "M2 DAG-adjusted (total effect)", "sociodemographics + residential location"),
  beta_env(fit_m2b, "M2b location as mediator", "sociodemographics only"),
  beta_env(car_sem.fit, "M3 over-adjusted (direct effect)", "+ cars in household + GA (mediators)"))

# check: M2 should be close to the total effect of ENV in the full SEM
tot_env <- standardizedSolution(car_sem.fit) %>% filter(op == ":=", lhs == "tot_ENV")
cat(sprintf("Total effect of ENV in the full SEM: %.3f [%.3f, %.3f] (should be close to M2)\n",
            tot_env$est.std, tot_env$ci.lower, tot_env$ci.upper))

slide8_out <- slide8 %>% mutate(across(c(beta, ci_lower, ci_upper), ~ round(.x, 3)), p = signif(p, 3))
print(slide8_out, row.names = FALSE)
write.csv(slide8_out, file.path(out_dir, "slide8_crude_adjusted_overadjusted.csv"), row.names = FALSE)

# Which confounder shifts the estimate most? Drop one confounder at a time from M2.
change <- do.call(rbind, lapply(x_vars, function(v) {
  f <- sem(adj_model(setdiff(x_vars, v)), data = sem_subset, estimator = estimator)
  b <- beta_env(f, v, "")$beta
  data.frame(dropped = v, label = var_labels[v], beta_without = round(b, 3),
             change_vs_M2 = round(b - slide8$beta[2], 3))
}))
change <- change[order(-abs(change$change_vs_M2)), ]
cat("\nChange in the ENV effect when one confounder is left out of M2:\n")
print(change, row.names = FALSE)
write.csv(change, file.path(out_dir, "slide8_change_in_estimate.csv"), row.names = FALSE)

# Coefficient plot (beta +- 95% CI per model), sized for the slide
plot_df <- slide8 %>%
  mutate(model = factor(model, levels = rev(model)),
         role  = c("crude", "adjusted", "adjusted", "over"))
p_s8 <- ggplot(plot_df, aes(beta, model)) +
  geom_vline(xintercept = 0, colour = "#c2c2c2", linewidth = 0.4) +
  geom_errorbar(aes(xmin = ci_lower, xmax = ci_upper, colour = role), width = 0, linewidth = 0.8, orientation = "y") +
  geom_point(aes(colour = role), size = 3.2) +
  geom_text(aes(label = sprintf("%.3f", beta)), nudge_y = 0.3, size = 3.4, colour = "#191919") +
  scale_colour_manual(values = c(crude = "#8c8c8c", adjusted = "#215caf", over = "#b7352d"), guide = "none") +
  labs(x = "Standardized effect of ENV on car km (std.all) with 95% CI", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#e7e7e7", linewidth = 0.3),
        axis.text.y = element_text(colour = "#191919"), axis.text.x = element_text(colour = "#666666"),
        axis.title.x = element_text(colour = "#666666", size = 9.5),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "slide8_coefficient_plot.png"), p_s8, width = 6.8, height = 3.0, dpi = 300, bg = "white")
cat("Written: slide8_crude_adjusted_overadjusted.csv, slide8_change_in_estimate.csv, slide8_coefficient_plot.png\n")