#------------------------00 HEADER -----------
# SEM to predict woody cover for my study area in the Serengeti 

#--------------------------01 Set up the environment ----
rm(list = ls()) # clear environment
# run the setup script for user-defined functions and Google Sheets authentication
source("D:/GitHub/2026-APCE/APCE2026-r-spatial-full/scripts/01-setup.R")
# authenticate Google Sheets access
gsheets_auth(email='h.olff@rug.nl')  # change in your own email address
# restore the libraries of the project 
renv::restore()

library(here)      # for getting your project start directory
library(tidyverse)
library(lavaan) # for SEM, install when needed
library(semPlot)
library(psych)
library(vegan)

#------------------READ THE DATA ----------------------
# these are the data as generated in script 02-r-spatial.R
pointdata<-readr::read_csv("G:/Shared drives/_Org OlffLab/Teaching/APCE/_general/APCE2026GIS/_MyData/pointdata.csv")
pointdata<-pointdata[complete.cases(pointdata),] # remove cases with missing values
pointdata

# make a panel plot (pairs plot) to inspect linearity of relations and expected normality of residuals
psych::pairs.panels(pointdata ,
                    stars = T, ellipses = F)

# make long format
names(pointdata)
pointdata_long<-pivot_longer(data=pointdata,
                             cols = elevation:FireFreq, # all except woody
                             names_to ="pred_var",
                             values_to = "pred_val")
pointdata_long

# panel plot
ggplot(data=pointdata_long, mapping=aes(x=pred_val,y=woody_tba,group=pred_var)) +
  geom_point() +
  geom_smooth() +
  ylim(0,40) +
  facet_wrap(~pred_var,scales="free") 

ggsave("./figures/woody_tba_vs_predictors.png", width = 297, height = 210, units = "mm",dpi=300)


#-------------------DO A PCA---------------------------
# Perform PCA 
pca_result <- vegan::pca(pointdata |> dplyr::select(-woody_tba),
                         scale = TRUE)
# Display a summary of the PCA
summary(pca_result)
# Plot the PCA
plot(pca_result, scaling = 2, type="n", xlab="",ylab="")  # Use scaling = 1 for distance preservation, scaling = 2 for correlations
# Add points for samples
points(pca_result, display = "sites", pch=pointdata$CorProtAr+1, bg = "blue", cex = 1)
# Add arrows for variables
arrows(0, 0, scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
       length = 0.1, col = "red")
# Label the variables with arrows
text(scores(pca_result, display = "species")[, 1], scores(pca_result, display = "species")[, 2], 
     labels = colnames(pointdata), col = "red", cex = 0.8, pos = 4)
# Add axis labels and a title
title(main = "PCA Biplot")
xlabel <- paste("PC1 (", round(pca_result$CA$eig[1] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
ylabel <- paste("PC2 (", round(pca_result$CA$eig[2] / sum(pca_result$CA$eig) * 100, 1), "%)", sep = "")
title(xlab=xlabel)
title(ylab=ylabel)
# add contours for woody cover
vegan::ordisurf(pca_result, pointdata$woody_tba, add = TRUE, col = "green4")


#-------------------SEM with lavaan ---------------------------
pointdata_std <- pointdata |>
  mutate_all(~(scale(.) %>% as.vector)) |>
  mutate(cec2 = cec^2) |>
  rename(cpa = core_protected_areas,
    dist2riv = distance2river) |>
  as_tibble()
pointdata_std

names(pointdata_std)

# define the structural equation model

# Model A - saturated model (0 degrees of freedom) - with with all possible paths
model1 <- '
  # structural model: regressions
  woody_tba ~ elevation + cec+ dist2riv + FireFreq
  FireFreq  ~ dist2riv + elevation + cec
  cec       ~ dist2riv + elevation
  # covariance between the exogenous variables 
  dist2riv      ~~ elevation
'
# Model B - reduced model - remove an important relation - direct path from Dist2riv to woody_tba
model2 <- '
  # structural model: regressions
  woody_tba ~ elevation + cec  + FireFreq
  FireFreq  ~ dist2riv + elevation
  cec       ~ dist2riv + elevation +FireFreq
  # covariances between the exogenous variables
  dist2riv      ~~ elevation
'
# not good - model is now siginificantly different from the nulll model, while it should not be
# we add the removed path back, and removing the covariance - because we have no theoretical justification for it
model3 <- '
  # structural model: regressions
  woody_tba ~ elevation + cec+ dist2riv + FireFreq
  FireFreq  ~ dist2riv + elevation + cec
  cec       ~ dist2riv + elevation
  # covariance between the exogenous variables 
  dist2riv      ~~ 0*elevation
'# this model is not signif different from the null model - so a "good model"

# further simplification maps show that cec is related to geology and elevation, but not to distance to river - so we remove that path
model4 <- '
  # structural model: regressions
  woody_tba ~ elevation + cec+ dist2riv + FireFreq
  FireFreq  ~ dist2riv + elevation + cec
  cec       ~  elevation
  # covariance between the exogenous variables 
  dist2riv      ~~ 0*elevation
'# this model is also not sign diff from saturated model so best model until now

# try a model with two latent variables: soilmoisture and livestock
model5 <- '
  # measurement model: define latent variables
  soilmoisture =~ dist2riv + rainfall
  livestock =~ cpa + elevation
  # structural model: regressions using latent variable
  woody_tba ~ livestock + soilmoisture + FireFreq
  FireFreq  ~ livestock + soilmoisture
  # covariances 
  livestock ~~ soilmoisture
'


# fit the model and show results
model<-model5  # select wich model you want to explore
model.fit <- lavaan::sem(model, data = pointdata_std, correlation=TRUE, std.lv = TRUE)
lavaan::summary(model.fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)

#  model coordinates (x = column, y = row) 
coords <- rbind(
  rainfall            = c(1, 1),
  dist2riv             = c(1, 3),
  FireFreq             = c(2, 1),
  cec                  = c(2, 3),
  woody_tba            = c(3, 2)
)

# match layout to the model's internal node order
g <- semPlot::semPlotModel(model.fit)
node_order <- as.character(g@Vars$name)

missing <- setdiff(node_order, rownames(coords))
if (length(missing)) stop("Missing coordinates for: ", paste(missing, collapse = ", "))
coords_ord <- coords[node_order, , drop = FALSE]

# plot
semPlot::semPaths(model.fit,
                  what = "std",
                  layout = coords_ord,
#                  exoCov = FALSE,          # hide automatic covariances between exogenous variables
                  intercepts = FALSE,      # hide intercept triangles
                  edge.label.cex = 1.2,
                  edge.label.position = 0.66,
                  sizeMan = 12,
                  sizeLat = 10,
                  nCharNodes = 0,
                  residuals = FALSE,
                  posCol = "darkgreen",    # positive coefficients
                  negCol = "red",          # negative coefficients
                  fade = FALSE,
                  mar = c(8, 8, 8, 8))


#-------------------Piecewise sem -----------------------------------------
# do not use the standardized data, as this would negative values for the poisson model
library(piecewiseSEM)
library(glmmTMB)

pointdata_std <- pointdata |>
  mutate(across(-FireFreq, ~ as.vector(scale(.)))) |>
  mutate(cec2 = cec^2) |>
  rename(cpa = core_protected_areas,
         dist2riv = distance2river) |>
  as_tibble()
pointdata_std

# 1. Specify each component model separately
mod_woody <- lm(
  woody_tba ~ FireFreq + cec + elevation + dist2riv,
  data = pointdata_std
)

summary(mod_woody)

hist(pointdata_std$woody_tba) # check distribution of response variable
mod_firefreq <- glm(
  FireFreq ~ cec+ elevation + dist2riv,
  family = poisson(link = "log"), 
  data = pointdata_std
)
summary(mod_firefreq)

mod_cec <- lm(
  cec ~ elevation,
  data = pointdata_std
)

summary(mod_cec)

# 2. Combine them into a piecewise SEM
model1_pw <- psem(
  mod_woody,
  mod_firefreq,
  mod_cec
)

# 3. Model summaries
summary(model1_pw)

