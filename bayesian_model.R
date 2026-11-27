source ("import_processing_biomass_data.R")
library(rethinking)
library(ggplot2)
library(tidyr)


#######processing data ###########

processin_data_model <- function (site, name ="cj", ind = FALSE) {
  result <- site %>%
    mutate(binom=paste(Gen, Spp, sep = "_"))

  if (ind == TRUE){
    result=count (result, binom,Fam,  Distri,sort =TRUE)
  }else {result <- mutate(result, basla_area = (pi*DAP^2)/4) %>%
    group_by(binom, Distri, Fam) %>%
    summarise(
      basal_area_ind = sum(basla_area),
      .groups = "drop"
    )}

      alti_site <- switch (name,
                         "bc"=803,
                         "it"=705,
                         "cj"=1467,
                         "Fsf"=1790,
                         "Fbar"=1307,
                         "bp"=1600)
    result$altitude <- rep(alti_site, length(result$binom))

    temp_max_site <- switch (name,
                         "bc"=27,
                         "it"=29,
                         "cj"=21,
                         "Fsf"=26,
                         "Fbar"=26,
                         "bp"=22)
    result$temp_max <- rep(temp_max_site, length(result$binom))

    temp_min_site <- switch (name,
                             "bc"=8,
                             "it"=10,
                             "cj"=4,
                             "Fsf"=4,
                             "Fbar"=4,
                             "bp"=3)
    result$temp_min <- rep(temp_min_site, length(result$binom))

    temp_mean_site <- switch (name,
                            "bc"=18,
                            "it"=20,
                            "cj"=14,
                            "Fsf"=16,
                            "Fbar"=16,
                            "bp"=14)
    result$temp_mean <- rep(temp_mean_site, length(result$binom))

    name_site <- switch (name,
                         "bc"="bc",
                         "it"="it",
                         "cj"="cj",
                         "Fsf"="Fsf",
                         "Fbar"="Fbar",
                         "bp"="bp")

    result$site <- rep(name_site, length(result$binom))

  result
}

bio.bc_model = processin_data_model (bio.bc, name = "bc", ind = T)
bio.It_model = processin_data_model (bio.It, name = "it", ind = T)
bio.cj_model = processin_data_model (bio.cj, name = "cj", ind = T)
bio.Fsf_model = processin_data_model (bio.Fsf, name = "Fsf", ind = T)
bio.Fbar_model = processin_data_model (bio.Fbar, name = "Fbar", ind = T)
bio.bp_model = processin_data_model (bio.bp, name = "bp", ind = T)


all_sites_model_ind <- bind_rows(
  bio.bc_model,
  bio.It_model,
  bio.cj_model,
  bio.Fsf_model,
  bio.Fbar_model,
  bio.bp_model
)


bio.bc_model = processin_data_model (bio.bc, name = "bc")
bio.It_model = processin_data_model (bio.It, name = "it")
bio.cj_model = processin_data_model (bio.cj, name = "cj")
bio.Fsf_model = processin_data_model (bio.Fsf, name = "Fsf")
bio.Fbar_model = processin_data_model (bio.Fbar, name = "Fbar")
bio.bp_model = processin_data_model (bio.bp, name = "bp")


all_sites_model_ba <- bind_rows(
  bio.bc_model,
  bio.It_model,
  bio.cj_model,
  bio.Fsf_model,
  bio.Fbar_model,
  bio.bp_model
)







ggplot(all_sites_model_ind,
       aes(altitude, n ,
           group = Distri, color = Distri)) +
  geom_point(alpha = 0.5) +
  theme_classic()







all_sites_model_ind <-
  mutate(all_sites_model_ind,
         distri_fac= factor(Distri),
         distri_integer = as.integer(distri_fac),
         distri_id = factor(distri_integer),
         spp_fac = factor (binom),
         spp_integer = as.integer(spp_fac),
         spp_id = factor(spp_integer),
         site_fac = factor (site),
         site_integer = as.integer(site_fac),
         site_id = factor(site_integer),
         log_n = log (n),
         temp_mean_scaled = as.numeric (scale(temp_mean)))

all_sites_model_ba <-
  mutate(all_sites_model_ba,
         distri_fac= factor(Distri),
         distri_integer = as.integer(distri_fac),
         distri_id = factor(distri_integer),
         spp_fac = factor (binom),
         spp_integer = as.integer(spp_fac),
         spp_id = factor(spp_integer),
         site_fac = factor (site),
         site_integer = as.integer(site_fac),
         site_id = factor(site_integer),
         basal_a_scaled = as.numeric (scale(basal_area_ind)),
         temp_mean_scaled = as.numeric (scale(temp_mean)) )

#######model n amostral poison ######
 model_test_ind <- ulam( alist(
    n ~ dpois (lambda),
    log (lambda) <- log_n +
      a[distri_id]  +  b1[distri_id] * temp_mean_scaled ,
    a[distri_id] ~ dnorm (0, 1),
    b1[distri_id] ~ dnorm (0, 1)
  ), data = all_sites_model_ind[, c("log_n",
                                "distri_id",
                                "temp_mean_scaled", "n")] ,
  chains=4 , cores=4
  )


precis (model_test_ind, depth = 2)
plot (precis (model_test_ind, depth = 2))


temp_seq <- seq(
  min(all_sites_model_ind$temp_mean_scaled, na.rm = TRUE),
  max(all_sites_model_ind$temp_mean_scaled, na.rm = TRUE),
  length.out = 100
)

distri_values <- sort(unique(all_sites_model_ind$distri_id))

pred_data <- expand.grid(
  temp_mean_scaled = temp_seq,
  distri_id = distri_values
)

# Hold log_n constant at its mean
pred_data$log_n <- mean(all_sites_model_ind$log_n, na.rm = TRUE)


lambda_pred <- link(
  model_test_ind,
  data = pred_data,
  n = 1000
)


pred_data <- pred_data %>%
  mutate(
    mean = apply(lambda_pred, 2, mean),
    lower = apply(lambda_pred, 2, PI, prob = 0.89)[1, ],
    upper = apply(lambda_pred, 2, PI, prob = 0.89)[2, ]
  )


ggplot() +
  geom_point(
    data = all_sites_model_ind,
    aes(
      x = temp_mean_scaled,
      y = n,
      color = factor(distri_id)
    ),
    alpha = 0.5
  ) +
  geom_ribbon(
    data = pred_data,
    aes(
      x = temp_mean_scaled,
      ymin = lower,
      ymax = upper,
      fill = factor(distri_id),
      group = distri_id
    ),
    alpha = 0.2
  ) +
  geom_line(
    data = pred_data,
    aes(
      x = temp_mean_scaled,
      y = mean,
      color = factor(distri_id),
      group = distri_id
    ),
    linewidth = 1
  ) +
  labs(
    x = "Mean temperature (scaled)",
    y = "Predicted number of individuals",
    color = "Distribution",
    fill = "Distribution"
  ) +
  theme_classic()

#####
#########model basal area normal########

model_simple_ab <- ulam( alist(
  basal_a_scaled ~ dnorm (mu, sigma),
  mu <- a[distri_id] + b_d[distri_id] * temp_mean_scaled ,
  a[distri_id] ~ dnorm (mu_a, sigma_a),
  b_d[distri_id] ~ dnorm (mu_b, sigma_b),
  mu_a ~ dnorm (0,0.5),
  mu_b ~ dnorm (0,1),
  c(sigma,sigma_a, sigma_b) ~ exponential (1))
  , data = all_sites_model_ba[, c("distri_id",
                                  "temp_mean_scaled",
                                  "basal_a_scaled")] ,
chains=4 , cores=4
)



ggplot(all_sites_model_ba,
       aes(temp_mean_scaled, basal_a_scaled ,
           group = Distri, color = Distri)) +
  geom_point(alpha = 0.5) +
theme_classic()


##plot preditos##

temp_seq <- seq(
  min (all_sites_model_ba$temp_mean_scaled),
  max (all_sites_model_ba$temp_mean_scaled), length.out = 100)

distri_values <- sort(unique(all_sites_model_ba$Distri))

pred_data <- expand.grid(
  temp_mean_scaled = temp_seq,
  distri_id = distri_values
)

mu_pred <- link(
  model_simple_ab,
  data = pred_data,
  n = 100
)

   # amostras x (idades x países)
pred_data <- pred_data %>%
  mutate(
    mean = apply(mu_pred, 2, mean),
    lower = apply(mu_pred, 2, PI, prob = 0.89)[1, ],
    upper = apply(mu_pred, 2, PI, prob = 0.89)[2, ]
  )
ggplot() +
  geom_point(
    data = all_sites_model_ba,
    aes(
      x = temp_mean_scaled,
      y = basal_a_scaled,
      color = Distri
    ),
    alpha = 0.5) +
  geom_ribbon(
    data = pred_data,
    aes(
      x = temp_mean_scaled,
      ymin = lower,
      ymax = upper,
      fill = factor(distri_id)),
    alpha = 0.2
  )+
  geom_line(
    data = pred_data,
    aes(
      x = temp_mean_scaled,
      y = mean,
      color = factor(distri_id),
      group = distri_id
    ),
    linewidth = 1
  ) +
  labs(
    x = "Mean temperature (scaled)",
    y = "Basal area (scaled)",
    color = "Distribution",
    fill = "Distribution"
  ) +
  theme_classic()

precis(model_simple_ab, depth =2)
plot (precis(model_simple_ab, depth =2))


########################
