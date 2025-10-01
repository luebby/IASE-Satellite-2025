# Startuplibrary(jpeg)
library(scales)
library(mosaic)

# https://www.lwl-museum-kunst-kultur.de/de/ausstellungen/kirchner-picasso/

# Read Image
img <- readJPEG("0967lm_2014_ohne_weirand.jpg__1920x920_q90_crop_subsampling-2_upscale.jpg")

# Check 
dimension <- dim(img)
dimension

# Convert array into matrix
img_rgb <- data.frame(
  x = rep(1:dimension[2], each = dimension[1]), # Row
  y = rep(dimension[1]:1, dimension[2]), # Column
  R = as.vector(img[,,1]), # Red
  G = as.vector(img[,,2]), # Green
  B = as.vector(img[,,3]) # Blue
)

# Number of different colors
n_color <- img_rgb %>%
  select(R,G,B) %>%
  unique() %>%
  nrow()
n_color

# k-means clustering
set.seed(1896)
k_means <- kmeans(img_rgb[,c("R","G","B")], centers = 8, 
                  iter.max = 25, nstart = 10)

# Show cluster size and color
coldist <- gf_col(k_means$size ~ 1:8, fill = rgb(k_means$centers)) %>%
  gf_labs(x="cluster", y="size")
coldist 
# Save
ggsave("Clusters.jpg", coldist , device = "jpg")

# Date frame
reduced.df <- k_means$centers[k_means$cluster,]
# Array
img_new <- array(NA, dimension)
for(i in 1:3) img_new[,,i] <- matrix(reduced.df[,i], nrow=dimension[1]) 
# Save
writeJPEG(img_new, "Image_Reduced.jpg")

