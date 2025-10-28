# My data PCA analysis
library(FactoMineR)
library(factoextra)
library(dplyr)
library(ggplot2)
library(ggrepel)

## Define data folder where the data set is located 
data_folder <- "D:/PCA_post"

## Import data set from the defined folder 
pca <- read.csv(file.path(data_folder, "PCA_data.csv"))

## Rename variables (removed accidental trailing space)
pca_eco <- pca %>%
  rename(
    "Climate Regulation"         = Climate.Regulation,
    "Flood control"              = Flood.control,
    "Erosion protection"         = Erosion.protection,
    "Protection from storm"      = Protection.from.storm,
    "Protection from tidal surge"= Protection.from.tidal.surge,  # <- no trailing space
    "Importance of tourism"      = Importance.of.tourism,
    "Importance of recreational" = Importance.of.recreational, 
    "Importance of aesthetics"   = Importance.of.aesthetics,
    "Importance of education"    = Importance.of.education,
    "Importance of research"     = Importance.of.research,
    "Habitat for animals"        = Habitat.for.animals,
    "Habitat for birds"          = Habitat.for.birds,
    "Habitat for fisheries"      = Habitat.for.fisheries,
    "Distance from Sea"          = Distance.from.Sea
  )


## Run PCA (keep your column drop by index)
eco.pca <- PCA(pca_eco[,-18], scale.unit = TRUE, ncp = 5, graph = TRUE)

# make sure Distance from Sea is a factor (discrete)
pca_eco$`Distance from Sea` <- as.factor(pca_eco$`Distance from Sea`)


# Create and store the biplot
p <- fviz_pca_biplot(
  eco.pca, 
  # Individuals
  geom.ind   = "point",
  fill.ind   = pca_eco$`Distance from Sea`,  # categorical
  col.ind    = "black",
  pointshape = 21, pointsize = 2,
  addEllipses = TRUE, repel = TRUE, ellipse.level = 0.95,
  ellipse.type = "convex",
  
  # Variables
  col.var = "contrib",
  gradient.cols = c("black", "#2E9FDF", "#FC4E07"),
  varname.size = 20,
  legend.title = list(fill = "Perception level", color = "Contribution"),
  labelsize = 6,
  palette = "jco"   # <- discrete palette (what you had originally)
) +
  theme(
    text = element_text(size = 16),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13)
  )

print(p)

## Save the plot as a high-resolution PNG in the same folder
ggsave(
  filename = file.path(data_folder, "PCA_biplot_highres.png"),
  plot = p,
  width = 12, height = 8, dpi = 600
)














## Make a grouped variable from the continuous distance for clean discrete coloring/ellipses
pca_eco <- pca_eco %>%
  mutate(
    `Distance group` = cut(
      `Distance from Sea`,
      breaks = quantile(`Distance from Sea`, probs = seq(0, 1, 0.25), na.rm = TRUE),
      include.lowest = TRUE,
      labels = c("Near", "Mid", "Far", "Very far")
    )
  )

## Select ONLY numeric features for PCA; exclude the distance fields
feature_cols <- pca_eco %>%
  select(where(is.numeric), -`Distance from Sea`) %>%  # keep numeric features, drop continuous distance
  names()

## Run PCA (no auto-plot)
set.seed(42)
eco.pca <- PCA(pca_eco[, feature_cols], scale.unit = TRUE, ncp = 5, graph = FALSE)

## Biplot with discrete groups and confidence ellipses
p <- fviz_pca_biplot(
  eco.pca,
  # Individuals
  geom.ind   = "point",
  pointshape = 21, pointsize = 2, col.ind = "black",
  habillage  = pca_eco$`Distance group`,     # grouping variable
  addEllipses = TRUE, ellipse.level = 0.95,  # confidence ellipses
  ellipse.type = "t",                        # use 't' or 'norm' for confidence ellipses
  repel = TRUE,
  
  # Variables
  col.var = "contrib",
  gradient.cols = c("black", "#2E9FDF", "#FC4E07"),
  varname.size = 5,              # 20 was very large; adjust as you like
  legend.title = list(fill = "Distance group", color = "Contribution"),
  labelsize = 4
) +
  theme(
    text = element_text(size = 16),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13)
  )

print(p)

## Save the plot next to the data (or change to an 'outputs' folder)
ggsave(
  filename = file.path(data_folder, "Ecosystem_paper", "PCA_biplot_highres1.png"),
  plot = p,
  width = 12, height = 8, dpi = 600
)
