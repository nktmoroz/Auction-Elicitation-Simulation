#0. Packages and Libraries **Must be run before any other section*----
library(ggplot2)
# 1. Regression plot----
mechs <- c("Vickrey", "English", "Dutch", "FPSB")
dummies <- c("is_vickrey", "is_english", "is_dutch", "is_fpsb")
inters <- c("is_vickrey:w_star", "is_english:w_star", "is_dutch:w_star", "is_fpsb:w_star")
levels_all <- c(mechs, "Perfect Elicitation (B* = W*)")

df_long <- do.call(rbind, lapply(seq_along(mechs), function(i) {
  d <- all_results[all_results[[dummies[i]]] == 1, c("w_star", "b_star")]
  data.frame(w_star = d$w_star, b_star = d$b_star,
             series = factor(mechs[i], levels = levels_all))
}))

b <- coef(reg_pooled)
get_b <- function(nm) {
  hit <- match(c(nm, paste(rev(strsplit(nm, ":")[[1]]), collapse = ":")), names(b), nomatch = 0)
  hit <- hit[hit > 0]
  if (length(hit) == 0 || is.na(b[hit[1]])) 0 else unname(b[hit[1]])
}

lines_df <- rbind(
  do.call(rbind, lapply(seq_along(mechs), function(i) {
    data.frame(series = factor(mechs[i], levels = levels_all),
               int = get_b(dummies[i]), slp = 1 + get_b(inters[i]))
  })),
  data.frame(series = factor("Perfect Elicitation (B* = W*)", levels = levels_all),
             int = 0, slp = 1)
)

cols <- c(Vickrey = "#D55E00", English = "#0072B2", Dutch = "#009E73",
          FPSB = "#CC79A7", "Perfect Elicitation (B* = W*)" = "#1F2421")
ltys <- c(Vickrey = "solid", English = "solid", Dutch = "solid",
          FPSB = "solid", "Perfect Elicitation (B* = W*)" = "dashed")

p_bid_accuracy <- ggplot() +
  geom_point(data = df_long, aes(w_star, b_star, color = series), alpha = 0.25, size = 1.6) +
  geom_abline(data = lines_df, aes(intercept = int, slope = slp, color = series, linetype = series), linewidth = 1) +
  scale_color_manual(name = NULL, breaks = levels_all, values = cols) +
  scale_linetype_manual(name = NULL, breaks = levels_all, values = ltys) +
  labs(title = "Willingness to Pay Elicitation Across Auction Formats",
       x = expression("Winner Willingness to Pay (" * W^"*" * ")"),
       y = expression("Winning Bid (" * B^"*" * ")")) +
  theme_bw(base_size = 12, base_family = "serif") +
  theme(plot.title = element_text(hjust = 0.5),
        panel.grid.minor = element_blank(),
        legend.position = c(0.24, 0.78),
        legend.background = element_rect(fill = "white", color = "grey70"),
        legend.key.width = unit(1.3, "cm")) +
  guides(color = guide_legend(override.aes = list(alpha = c(rep(0.8, 4), 1),
                                                  linetype = unname(ltys),
                                                  linewidth = 1,
                                                  shape = NA)),
         linetype = "none")

print(p_bid_accuracy)
#2. Linearity Scatter Plots----
mechs <- c("Vickrey", "English", "Dutch", "FPSB")
dummies <- c("is_vickrey", "is_english", "is_dutch", "is_fpsb")

resid_df <- do.call(rbind, lapply(seq_along(mechs), function(i) {
  idx <- which(all_results[[dummies[i]]] == 1)
  data.frame(
    w_star = all_results$w_star[idx],
    resid = residuals(reg_pooled)[idx],
    mechanism = factor(mechs[i], levels = mechs)
  )
}))

cols <- c(Vickrey = "#D55E00", English = "#0072B2", Dutch = "#009E73", FPSB = "#CC79A7")

p_resid <- ggplot(resid_df, aes(x = w_star, y = resid, color = mechanism)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#1F2421", linewidth = 0.8) +
  geom_point(alpha = 0.25, size = 1.5) +
  geom_smooth(method = "loess", se = FALSE, color = "black", linewidth = 1) +
  facet_wrap(~ mechanism, ncol = 2) +
  scale_color_manual(values = cols, guide = "none") +
  labs(
    title = "Linearity Check: Pooled Residuals vs. Willingness to Pay",
    x = expression("Winner Willingness to Pay (" * W^"*" * ")"),
    y = "Residual"
  ) +
  theme_bw(base_size = 12, base_family = "serif") +
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "grey95")
  )

print(p_resid)