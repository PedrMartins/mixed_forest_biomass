source ("import_processing_biomass_data.R")
library(rethinking)
library(ggplot2)
library(tidyr)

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
       aes(altitude, n,
           group = Distri, color = Distri)) +
  geom_point(alpha = 0.5) +
  theme_classic()



all_sites_model_ind <-
  mutate(all_sites_model,
         distri_fac= factor(Distri),
         distri_integer = as.integer(distri_fac),
         distri_id = factor(distri_integer),
         spp_fac = factor (binom),
         spp_integer = as.integer(spp_fac),
         spp_id = factor(spp_integer),
         log_n = log (n))

#######model n amostral poison ######
 model_simple <- ulam( alist(
    n ~ dpois (lambda),
    log (lambda) <- log_n + a[distri_id] + b_d[distri_id] * temp_mean ,
    a[distri_id] ~ dnorm (mu_a, sigma_a),
    b_d[distri_id] ~ dnorm (mu_b, sigma_b),
    mu_a ~ dnorm (0,0.5),
    mu_b ~ dnorm (0,1),
    c(sigma_a, sigma_b) ~ exponential (1),
    gq> vector[pais]:b <<- b0 + bz * sigma_pais
  ), data = all_sites_model_ind[, c("log_n",
                                "distri_id",
                                "temp_mean", "n")] ,
  chains=4 , cores=4
  )



precis (model_simple, depth = 2)
plot (precis (model_simple, depth = 2))


#########model basal area normal########

model_simple <- ulam( alist(
  n ~ dnorm (mu. sigma),
  mu <- a[distri_id] + b_d[distri_id] * temp_mean ,
  a[distri_id] ~ dnorm (mu_a, sigma_a),
  b_d[distri_id] ~ dnorm (mu_b, sigma_b),
  mu_a ~ dnorm (0,0.5),
  mu_b ~ dnorm (0,1),
  c(sigma,sigma_a, sigma_b) ~ exponential (1),
  gq> vector[pais]:b <<- b0 + bz * sigma_pais
), data = all_sites_model_ind[, c("log_n",
                                  "distri_id",
                                  "temp_mean", "n")] ,
chains=4 , cores=4
)

