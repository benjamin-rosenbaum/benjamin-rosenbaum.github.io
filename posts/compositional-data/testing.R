# check also https://ecogambler.netlify.app/blog/plant-community-dirichlet/

rm(list=ls())

library("brms")
library("ggplot2")
library("bayesplot")


# mite -------------------------------------------------------------------------

library("vegan")

data(mite, mite.env)

top <- names(sort(colSums(mite), decreasing = TRUE))[1:5]
Y <- as.matrix(cbind(mite[, top], other = rowSums(mite) - rowSums(mite[, top])))

d <- mite.env
d$Y <- Y
d$total <- rowSums(Y)
d$water <- as.numeric(scale(d$WatrCont))

fit_mn <- brm(Y | trials(total) ~ water, 
              data = d, 
              family = multinomial(),
              backend = "stanli")

fit_dm <- update(fit_mn, 
                 family = dirichlet_multinomial(), 
                 backend = "stanli")

summary(fit_mn)
summary(fit_dm)

LOO(fit_mn, fit_dm)

# pp_check(fit_mn, ndraws=100)

plot(conditional_effects(fit_mn, categorical=TRUE))
plot(conditional_effects(fit_dm, categorical=TRUE))

#

ppc_data <- function(fit, d, ndraws = 1000) {
  yrep <- posterior_predict(fit, ndraws = ndraws)   # draws x sites x categories
  prop <- sweep(yrep, 2, d$total, "/")              # counts -> proportions
  list(
    y     = as.vector(d$Y / d$total),
    yrep  = matrix(prop, nrow = dim(prop)[1]),      # draws x (sites * categories)
    group = factor(rep(colnames(d$Y), each = nrow(d$Y)), levels = colnames(d$Y)),
    x     = rep(d$WatrCont, times = ncol(d$Y))
  )
}

p <- ppc_data(fit_mn, d)
ppc_intervals_grouped(p$y, p$yrep, x = p$x, group = p$group, prob_outer = 0.95) +
  labs(x = "Water content (g/L)", y = "Proportion")
ppc_stat_grouped(p$y, p$yrep, group = p$group, stat = "mean")
ppc_stat_grouped(p$y, p$yrep, group = p$group, stat = "sd")

p <- ppc_data(fit_dm, d)
ppc_intervals_grouped(p$y, p$yrep, x = p$x, group = p$group, prob_outer = 0.95) +
  labs(x = "Water content (g/L)", y = "Proportion")
ppc_stat_grouped(p$y, p$yrep, group = p$group, stat = "mean")
ppc_stat_grouped(p$y, p$yrep, group = p$group, stat = "sd")



# Question: does LCIL dominate at water = mean+2sd already?