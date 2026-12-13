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
  as_tibble()
pointdata_std

names(pointdata_std)

# define the structural equation model
model1 <- '
  woody_tba ~ cec  + FireFreq + distance2river
  FireFreq  ~ rainfall + core_protected_areas + cec
  rainfall  ~ elevation
  cec       ~ distance2river + elevation
  # covariances among exogenous variables
  elevation      ~~ distance2river
  elevation      ~~ core_protected_areas
'

# alternative model with latent variables
model2 <- '
  # measurement model: define latent variable
  soilfertility =~ cec + distance2river + elevation
  # structural model: regressions using latent variable
  woody_tba ~ soilfertility  + FireFreq + distance2river
  FireFreq  ~ rainfall + core_protected_areas + soilfertility
  rainfall  ~ elevation
  cec       ~ distance2river + elevation
  # covariances among exogenous variables
  elevation      ~~ distance2river
  elevation      ~~ core_protected_areas
'

# fit the model
model1.fit <- lavaan::sem(model1, data = pointdata_std, correlation=FALSE)

# results
lavaan::summary(model1.fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)

# coordinates (x = column, y = row)
coords <- rbind(
  core_protected_areas = c(1, 1),
  elevation            = c(1, 2),
  distance2river       = c(1, 3),
  rainfall             = c(3, 2),
  FireFreq             = c(5, 1),
  cec                  = c(5, 2),
  woody_tba            = c(7, 2)
)

# match layout to the model's internal node order
g <- semPlot::semPlotModel(model1.fit)
node_order <- as.character(g@Vars$name)

missing <- setdiff(node_order, rownames(coords))
if (length(missing)) stop("Missing coordinates for: ", paste(missing, collapse = ", "))
coords_ord <- coords[node_order, , drop = FALSE]

# plot
semPlot::semPaths(model1.fit,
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
