#0. packages. **Must be run before any other test** ----

library(car) #used to run Joint Wald F-tests
library(sandwich) #used to account for clustered and heteroskedatic standard error
library(lmtest) #used to view regression information after updating standard error

#1. Setup Pooled Regression **Must be run before any other test**----
#Fit a pooled regression model with dummy variables for each auction mechanism.
#Ensure proper standard error for clustered and heteroskedastic data

reg_pooled <- lm(
  b_star ~ 0 + offset(w_star) +
    is_english + is_english:w_star +
    is_vickrey + is_vickrey:w_star +
    is_dutch   + is_dutch:w_star +
    is_fpsb    + is_fpsb:w_star,
  data = all_results
)
#Use vcovCL() to account for clustering and heteroskedasticity
rob_vcov <- vcovCL(reg_pooled, cluster = ~batch_id)

print(coeftest(reg_pooled, vcov. = rob_vcov))

#2. English Linearity Test ----
#Compare R^2 and RMSE values for English auctions with linear and quadratic models
eng_data <- subset(all_results, is_english == 1)
eng_lin  <- lm(b_star ~ w_star, data = eng_data)
eng_quad <- lm(b_star ~ poly(w_star, 2, raw = TRUE), data = eng_data)

c(r2_lin = summary(eng_lin)$r.squared,
  r2_quad   = summary(eng_quad)$r.squared,
  rmse_lin  = sqrt(mean(resid(eng_lin)^2)),
  rmse_quad = sqrt(mean(resid(eng_quad)^2)))

#3. Omnibus Test Across Mechanisms ----
# Joint Wald F-test checking whether all mechanisms share identical intercepts and slopes

omnibus_test <- linearHypothesis(reg_pooled, c(
  "is_english - is_vickrey = 0",
  "is_english - is_dutch   = 0",
  "is_english - is_fpsb    = 0",
  "is_english:w_star - w_star:is_vickrey = 0",
  "is_english:w_star - w_star:is_dutch   = 0",
  "is_english:w_star - w_star:is_fpsb    = 0"
), vcov. = rob_vcov)

print(omnibus_test)

#4. Pairwise mechanisms comparison----
#Joint Wald F-tests to ensure statistically distinct slopes and intercepts across mechanisms

#Define slope and intercept names for all mechanisms
auctions <- list(
  English = c("is_english", "is_english:w_star"),
  Vickrey = c("is_vickrey", "w_star:is_vickrey"),
  Dutch   = c("is_dutch",   "w_star:is_dutch"),
  FPSB    = c("is_fpsb",    "w_star:is_fpsb")
)

pairs <- combn(names(auctions), 2, simplify = FALSE)

#Create pairwise matrix
names_vec <- names(auctions)
F_mat <- matrix(NA, 4, 4, dimnames = list(names_vec, names_vec))
p_mat <- matrix(NA, 4, 4, dimnames = list(names_vec, names_vec))

#Iterate over every pair of mechanisms and run joint Wald F-test
for (p in pairs) {
  a1 <- auctions[[p[1]]]
  a2 <- auctions[[p[2]]]
  wt <- linearHypothesis(reg_pooled, c(
    paste(a1[1], "-", a2[1], "= 0"),
    paste(a1[2], "-", a2[2], "= 0")
  ), vcov. = rob_vcov)
  
  F_mat[p[1], p[2]] <- round(wt$F[2], 2)
  p_mat[p[1], p[2]] <- signif(wt$`Pr(>F)`[2], 3)
}

print(F_mat)
print(p_mat)

#5. Truthful Bidding Testing ----
#Joint Wald F-tests comparing each mechanism to the theoretical benchmark (B*=W*)
hypotheses <- list(
  English = c("is_english = 0", "is_english:w_star = 0"),
  Vickrey = c("is_vickrey = 0", "w_star:is_vickrey = 0"),
  Dutch   = c("is_dutch = 0",   "w_star:is_dutch = 0"),
  FPSB    = c("is_fpsb = 0",    "w_star:is_fpsb = 0")
)

tests <- lapply(hypotheses, linearHypothesis, model = reg_pooled, vcov. = rob_vcov)
print(tests)

#6. RMSE and MAE Testing-----
#Computes RMSE, MAE and their difference based off the benchmark (W*-B*)

err <- all_results$w_star - all_results$b_star

mech <- list(
  English = all_results$is_english == 1,
  Vickrey = all_results$is_vickrey == 1,
  Dutch = all_results$is_dutch == 1,
  FPSB = all_results$is_fpsb == 1
)

rmse <- c()
mae <- c()
for (i in names(mech)){
  rmse[i] <- sqrt(mean(err[mech[[i]]]^2))
  mae[i] <- mean(abs(err[mech[[i]]]))
}

print(rmse)
print(mae)
print(rmse - mae)