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














