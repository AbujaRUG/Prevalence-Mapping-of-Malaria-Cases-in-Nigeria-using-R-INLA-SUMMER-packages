#++++++++++++++++++++++++++++++++++++++++++++++++++++++++#
# HANDS-ON WEBINAR ON PREVALENCE MAPPING OF MALARIA CASES

# Installation and loading of packages using pacman
#if (!require("pacman")) install.packages("pacman");library(pacman)
#p_load(haven, tidyverse)

# If package is on CRAN
install.packages()

# If not on CRAN like INLA
install.packages("INLA",repos=c(getOption("repos"),
      INLA="https://inla.r-inla-download.org/R/testing"), 
     dep=TRUE)
# In case it failed to install, run options(timeout=6000) 
# Rerun the above again
options(timeout=6000)
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++#
library(haven)
library(tidyverse)
library(patchwork)
library(sf)
library(SUMMER)
library(surveyPrev)
library(spdep)
library(INLA)

#Data
MIS_21 <- read_dta("DHS DATA/NG_2021_MIS/NGPR81DT/NGPR81FL.DTA")

MIS_21 <- read_dta("DHS DATA/NG_2021_MIS/NGPR81DT/NGPR81FL.DTA")

View(MIS_21)
dim(MIS_21)
# Malaria test results hml35
table(MIS_21$hml35)

# Checking the meaning of 0,1,3, 4 and 6
attributes(MIS_21$hml35)$labels

# Matching operator %in%
MIS_21 <- MIS_21 |> filter(hml35 %in% c(0, 1))
table(MIS_21$hml35)

# Selecting variable for SUMMER packages
df21 <- MIS_21 |> select(
 REGCODE = 'hv024',cluster='hv001',HH_no='hv002',
  weight ='hv005',strata = 'hv025', 'hml35',Age = "hv105"
) |> filter(!is.na(hml35), hml35 %in% c(0, 1)) |> 
  mutate(
    cases = ifelse(hml35 == 1, 1, 0),
    REGCODE = REGCODE *10)
dim(df21)
View(df21)
# IMPUTING STATE NAME LIKE THAT OF THE MAP
reg_data <- data.frame(
  REGCODE = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120, 130, 140, 150, 160, 170, 180, 190, 200, 210, 220, 230, 240, 250, 260, 270, 280, 290, 300, 310, 320, 330, 340, 350, 360, 370),
  REGNAME = c('Sokoto', 'Zamfara', 'Katsina', 'Jigawa', 'Yobe', 'Borno', 'Adamawa', 'Gombe', 'Bauchi', 'Kano', 'Kaduna', 'Kebbi', 'Niger', 'FCT Abuja', 'Nasarawa', 'Plateau', 'Taraba', 'Benue', 'Kogi', 'Kwara', 'Oyo', 'Osun', 'Ekiti', 'Ondo', 'Edo', 'Anambra', 'Enugu', 'Ebonyi', 'Cross River', 'Akwa Ibom', 'Abia', 'Imo', 'Rivers', 'Bayelsa', 'Delta', 'Lagos', 'Ogun')
)

data21 <- merge(df21, reg_data,by = "REGCODE", all.x = TRUE)

sum(is.na(data21))
dim(data21)
View(data21)
table(data21$REGNAME)

data <- data21|> 
  group_by(REGCODE, REGNAME) |> summarise(
    y = sum(cases, na.rm = TRUE),
    n = n(),
    prev_direct = y / n
  )
View(data)

#++++++++++++++++++++++++++++++++++++++++++++++++++++++#
#+++++++++++++++++    Map  ++++++++++++++++++++++++++++#
map <- st_read("Nigeria 2018 DHS sdr shapefiles/sdr_subnational_boundaries2.shp")
View(map)

#plot(map)
#head(st_geometry(map))
plot(st_geometry(map))

map |> ggplot() + 
  geom_sf(fill = NA, color = "black") +
  geom_sf_text(aes(label = REGNAME),  
               size = 3, 
               color = "black",
               fontface = "bold") +
  theme_minimal() +
  labs(title = "Map of Nigeria with State Names")

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++#
#+++++++++++++++ NEIGHBORHOOD MATRIX  +++++++++++++++++++#
nb <- poly2nb(map, queen = TRUE)
head(nb)
View(nb)

#PLOT OF NEIGHBORHOOD
plot(st_geometry(map), border = "blue")
plot.nb(nb, st_geometry(map), add=TRUE)


# Neighborhood by example (using kogi state)
id <- 19 # area id for kogi state
map$neighbors <- "other"
map$neighbors[id] <- "area"
map$neighbors[nb[[id]]] <- "neighbors"

# plot neighbor of kogi state
map |> ggplot() + aes(fill = neighbors)+
  geom_sf() + theme_bw()+scale_fill_manual(values = c("red","gray","white"))


nb2INLA("map.adj", nb)
amat <- inla.read.graph(filename = "map.adj")

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++#
# for Fay-Herriot
NigGraph <- getAmat(map, map$REGNAME)
View(NigGraph)

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++#
#+++++++++++++ FITTING THE MODELS +++++++++++++++++++++++#
# Fay-Herriot Model
# MIS 2021
fit.MIS21 <- smoothSurvey(data = data21, Amat = NigGraph,
                          response.type = "binary", responseVar = "cases",
                          strataVar="strata", weightVar="weight",
                          regionVar="REGNAME", clusterVar = "~cluster + HH_no",
                          pc.u = 1,pc.alpha = 0.01,pc.u.phi = 0.5,
                          pc.alpha.phi = 2/3,CI = 0.95)

summary(fit.MIS21$fit)
View(fit.MIS21$HT)
View(fit.MIS21$smooth)
View(fit.MIS21$direct)
prev_FH <- inla.tmarginal(function(x) exp(x)/(1+exp(x)),
                              fit.MIS21$fit$marginals.fixed[[1]])

inla.zmarginal(prev_FH)
#################################################
# Direct_Bym2 model
# Prior (PC)
prior <- list(
  prec = list(
    prior = "pc.prec",
    param = c(0.5 / 0.31, 0.01)),
  phi = list(
    prior = "pc",
    param = c(0.5, 2/3))
)

data$idarea <- as.numeric(data$REGCODE/10)

formula <- y ~ f(idarea, model = "bym2", graph = amat, hyper = prior)

options <- list(dic = TRUE, mlik = TRUE, cpo = TRUE, 
                openmp.strategy = "default")

model_bym2 <- inla(formula, family = "binomial", control.compute = options, 
                        data = data,
                        Ntrials = data$n,
                        control.predictor = list(compute =TRUE), 
                        verbose = FALSE)



prob.malaria <- inla.tmarginal(function(x) exp(x)/(1+exp(x)),
                              model_bym2$marginals.fixed[[1]])

inla.zmarginal(prob.malaria) # The national prevalence

summary(model_bym2)
##################################################
# Model Comparison
# BYM2 Model
model_bym2$dic$dic
model_bym2$mlik
sum(log(model_bym2$cpo$cpo))

# Fay-Herriot model
fit.MIS21$fit$mlik
fit.MIS21$fit$dic$dic
sum(log(fit.MIS21$fit$cpo$cpo))
#####################################################
# Mapping
# Direct mapping
map$direct_prev <- fit.MIS21$direct$direct.est
View(map)
Direct_map <- ggplot(data = map) +
  geom_sf(aes(fill = direct_prev)) + 
  scale_fill_distiller(palette = "RdYlBu", name = 'Prevalence') +
  labs(title = "Map of U5MP estimates from the design-based estimator") + 
  theme_minimal() + 
  theme(legend.position = "right")

Direct_map
# Fay-Harriot Mapping
map$prev_Fay_H <- SUMMER::expit(fit.MIS21$fit$summary.fitted.values$mean)

Fay_map <- ggplot(data = map) +
  geom_sf(aes(fill = prev_Fay_H)) + 
  scale_fill_distiller(palette = "RdYlBu", name = 'Prevalence') +
  labs(title = "Map of U5MP estimates from the smoothed direct model") + 
  theme_minimal() + 
  theme(legend.position = "right")

Fay_map
# BYM2 Mapping
map$prev_BYM2 <- model_bym2$summary.fitted.values$mean

View(map)
BYM_map <- ggplot(data = map) +
  geom_sf(aes(fill = prev_BYM2)) + 
  scale_fill_distiller(palette = "RdYlBu", name = 'Prevalence') +
  labs(title = "Map of U5MP estimates from the smoothed model") + 
  theme_minimal() + 
  theme(legend.position = "right")

BYM_map

Nig_map <- ggplot(map) + 
  geom_sf(aes(fill=OTHREGNA), color = "black", size = 0.2)+
  geom_sf_text(aes(label = REGNAME), size =3, color="black",fontface="bold")+
  theme_void() +
  labs(
    title = "Nigeria map",
    fill = "Region"
  )+
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )
Nig_map
# Using patchwork to arrange
(Nig_map + Direct_map) / (Fay_map + BYM_map)
Fay_map + BYM_map
Nig_map | Fay_map
#################################################### 
 fit.MIS21$smooth$CI_width <- fit.MIS21$smooth$upper - fit.MIS21$smooth$lower
 Plot_MIS21_CI <- mapPlot(fit.MIS21$smooth, geo = map,
                           by.data = "region", by.geo = "REGNAME",
                           variables = "CI_width", label = "Smoothed direct estimates 95% CI width for U5MP",
                           legend.label = "95% CI \n width", ylim = c(0, 0.3))

 Scatter_plot <- surveyPrev::scatterPlot(res1=fit.MIS21$direct,
                         res2=fit.MIS21$smooth,
                         value1="direct.est",
                         value2="mean",
                         by.res1="region",
                         by.res2="region",
                         title="NMIS 2010 Estimates",
                         label1="Direct estimates",
                         label2="Smoothed direct estimates")
 
Plot_MIS21_CI + Scatter_plot 
