dat_list <- as.list(all_sites_model_ind[, c("n", "spp_loc_id",
                                            "distri_id", "temp_mean_scaled")])


post <- extract.samples(model_test_ind)

get_lambda <- function(row, data = all_sites_model_ind) {
  id   <- data$spp_loc_id[row]
  dist <- data$distri_id[row]
  x    <- data$temp_mean_scaled[row]
  exp(post$a[, id] + post$b1[, dist] * x)   # one value per posterior sample
}




mu_obs <- lam / (1 - exp(-lam))


pred_pmf <- function(row, kmax = NULL) {
  lam <- get_lambda(row)
  if (is.null(kmax)) kmax <- ceiling(quantile(lam, 0.99) * 2) + 10
  k <- 1:kmax
  pmf <- sapply(k, function(kk) mean(dpois(kk, lam) / (1 - exp(-lam))))
  data.frame(k = k, p = pmf)
}

plot_row <- function(row, data = all_sites_model_ind) {
  d   <- pred_pmf(row)
  obs <- data$n[row]
  lam <- get_lambda(row)

  par(mfrow = c(1, 2))

  # (a) posterior density of lambda
  dens(lam, lwd = 2, xlab = "lambda (untruncated mean)",
       main = data$spp_loc[row])

  # (b) posterior predictive distribution of the count
  plot(d$k, d$p, type = "h", lwd = 3, col = col.alpha("black", 0.7),
       xlab = "count (n >= 1)", ylab = "probability",
       main = "Posterior predictive")
  abline(v = obs, col = "red", lwd = 2)
  legend("topright", legend = paste("observed n =", obs),
         col = "red", lwd = 2, bty = "n")

  par(mfrow = c(1, 1))
}


row <- which(all_sites_model_ind$binom == "Drimys_brasiliensis" &
               all_sites_model_ind$site  == "cj")

lam <- get_lambda(row)
plot_row(row)


