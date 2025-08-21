library(sp)
library(ncdf4) # package for netcdf manipulation
library(raster) # package for raster manipulation
library(ggplot2) # package for plotting
library(lubridate)
library(ggpubr)
library(patchwork)
library(dplyr)
library(gridExtra)
library(simplecolors)
library(grid)
library(gridGraphics)
library(cowplot)

world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")


make_arrow_legend_equal_width <- function() {
  # 设置 breaks 和 labels
  labels <- c("0", "0.01", "0.1", "0.2", "0.3", "0.4", "0.5", "0.6", "0.7")
  
  # 颜色数量必须比标签少 1
  colors <- c("white", "#FEE5D9", "peachpuff", "salmon1", "chocolate1",
              "orange", "red1", "orangered3")  # ✅ 8个
  
  n <- length(colors)
  scale_factor <- 0.5
  
  df <- data.frame(
    xmin = (0:(n - 1)) * scale_factor,
    xmax = (1:n) * scale_factor,
    fill = colors
  )
  
  arrow_df <- data.frame(
    x = c(n, n + 0.5, n) * scale_factor,
    y = c(0, 0.5, 1)
  )
  
  ggplot() +
    geom_rect(data = df,
              aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 1, fill = fill),
              color = "black", show.legend = FALSE) +
    geom_polygon(data = arrow_df, aes(x = x, y = y),
                 fill = "darkred", color = "black") +
    scale_fill_identity() +
    scale_x_continuous(
      breaks = (0:n) * scale_factor,
      labels = labels,
      expand = c(0, 0)
    ) +
    coord_fixed(ratio = 0.07) +
    labs(x = expression("Burnt Fraction (yr"^{-1}*")"), y = NULL) +
    theme_minimal(base_size = 10) +
    theme(
      axis.title.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid = element_blank(),
      panel.background = element_blank(),
      axis.line.y = element_blank(),
      plot.margin = margin(0, 0, 0, 0)
    )
  
}















############## load GFED4，Spatial resolution is 2.500000 1.894737,time series in 2005###############
GFED4<- brick("~/Desktop/FireMIP/rCLM/GFED4.fBA.95.144.2005.2011.30days.nc")
# A plot showing the averaged burned from GFED 4
GFED4_df <- as.data.frame(GFED4 , xy = TRUE)
years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(GFED4_df), value = TRUE)
  sum_result <- rowSums(GFED4_df[cols_to_sum])
  new_column_name <- paste0("GFED4_sum_", year)
  GFED4_df[[new_column_name]] <- sum_result
}

GFED4_df <-GFED4_df %>%
  mutate(GFED4_avg_2005_2011 = rowMeans(select(., GFED4_sum_2005:GFED4_sum_2011), na.rm = TRUE))

longitude <- GFED4_df$x
latitude <- GFED4_df$y

GFED4_df$Burnt_Fraction_Category <- cut(
  GFED4_df$GFED4_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

G4 <- ggplot(data = GFED4_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") + 
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "GFED4", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),
        plot.title = element_blank(),
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines

G4 <- G4 + annotate("text", x = -130, y = -50, label = "GFED4", size = 5, fontface = "bold")
# Print the plot
print(G4)

########### load GFED4s，Spatial resolution is 2.500000 1.894737,time series in 2005-2011############
GFED4s <- brick("~/Desktop/FireMIP/rCLM/GFED4s.fBA.95.144.2005.2011.30days.nc")
# A plot showing the averaged burned from GFED 4s
GFED4s_df <- as.data.frame(GFED4s , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(GFED4s_df), value = TRUE)
  sum_result <- rowSums(GFED4s_df[cols_to_sum])
  new_column_name <- paste0("GFED4s_sum_", year)
  GFED4s_df[[new_column_name]] <- sum_result
}

GFED4s_df <-GFED4s_df %>%
  mutate(GFED4s_avg_2005_2011 = rowMeans(select(., GFED4s_sum_2005:GFED4s_sum_2011), na.rm = TRUE))

GFED4s_df$Burnt_Fraction_Category <- cut(
  GFED4s_df$GFED4s_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

G4s <- ggplot(data = GFED4s_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") + 
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "GFED4s", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +  
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines

G4s <- G4s + annotate("text", x = -130, y = -50, label = "GFED4s", size = 5, fontface = "bold")

print(G4s)


############# load CCI_MERIS，Spatial resolution is 2.500000 1.894737,time series in 2005-2011#########
CCI_MERIS<- brick("~/Desktop/FireMIP/rCLM/Fire_cci.fBA.95.144.2005.2011.30days.nc")
#A plot showing the averaged burned from CCI MERIS
CCI_MERIS_df <- as.data.frame(CCI_MERIS , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(CCI_MERIS_df), value = TRUE)
  sum_result <- rowSums(CCI_MERIS_df[cols_to_sum])
  new_column_name <- paste0("CCI_MERIS_sum_", year)
  CCI_MERIS_df[[new_column_name]] <- sum_result
}

CCI_MERIS_df <-CCI_MERIS_df %>%
  mutate(CCI_MERIS_avg_2005_2011 = rowMeans(select(., CCI_MERIS_sum_2005:CCI_MERIS_sum_2011), na.rm = TRUE))


CCI_MERIS_df$Burnt_Fraction_Category <- cut(
  CCI_MERIS_df$CCI_MERIS_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

MERIS<- ggplot(data = CCI_MERIS_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +  
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "CCI MERIS", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines

MERIS <- MERIS + annotate("text", x = -130, y = -50, label = "CCI MERIS", size = 5, fontface = "bold")

print(MERIS)

##########load CCI_MODIS，Spatial resolution is 2.500000 1.894737,time series in 2005-2011#############
CCI_MODIS<- brick("~/Desktop/FireMIP/rCLM/Fire_cciV5.fBA.95.144.2005.2011.30days.nc")
#A plot showing the averaged burned from CCI MODIS
CCI_MODIS_df <- as.data.frame(CCI_MODIS , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(CCI_MODIS_df), value = TRUE)
  sum_result <- rowSums(CCI_MODIS_df[cols_to_sum])
  new_column_name <- paste0("CCI_MODIS_sum_", year)
  CCI_MODIS_df[[new_column_name]] <- sum_result
}

CCI_MODIS_df <-CCI_MODIS_df %>%
  mutate(CCI_MODIS_avg_2005_2011 = rowMeans(select(., CCI_MODIS_sum_2005:CCI_MODIS_sum_2011), na.rm = TRUE))

CCI_MODIS_df$Burnt_Fraction_Category <- cut(
  CCI_MODIS_df$CCI_MODIS_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

MODIS<- ggplot(data = CCI_MODIS_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +  
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "CCI MODIS", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none"
         )  
MODIS <- MODIS + annotate("text", x = -130, y = -50, label = "CCI MODIS", size = 5, fontface = "bold")

print(MODIS)

##########load MCD64C6，Spatial resolution is 2.500000 1.894737,time series in 2005-2011##############
MCD64C6<- brick("~/Desktop/FireMIP/rCLM/MCD64C6.fBA.95.144.2005.2011.30days.nc")
#A plot showing the averaged burned for MCD64C6
MCD64C6_df <- as.data.frame(MCD64C6 , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(MCD64C6_df), value = TRUE)
  sum_result <- rowSums(MCD64C6_df[cols_to_sum])
  new_column_name <- paste0("MCD64C6_sum_", year)
  MCD64C6_df[[new_column_name]] <- sum_result
}

MCD64C6_df <-MCD64C6_df %>%
  mutate(MCD64C6_avg_2005_2011 = rowMeans(select(., MCD64C6_sum_2005:MCD64C6_sum_2011), na.rm = TRUE))

MCD64C6_df$Burnt_Fraction_Category <- cut(
  MCD64C6_df$MCD64C6_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

M6<- ggplot(data = MCD64C6_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") + 
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "MCD64C6", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(), 
        plot.title = element_blank(),
        axis.title.x =element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none"
  )

M6 <- M6 + annotate("text", x = -130, y = -50, label = "MCD64C6", size = 5, fontface = "bold")

print(M6)



#legend_plot <- make_arrow_legend_equal_width()

final_plot <- plot_grid(
  M6,               # 你的地图主图
  legend_plot,      # 等宽颜色图例
  ncol = 1, 
  rel_heights = c(1, 0.12)
)

#print(final_plot)


ggsave("~/Desktop/FireMIP/M6.png", plot = final_plot, width = 9, height = 6, dpi = 300)






















###################### JULES, Spatial resolution is 2.500000 1.894737###############################################
# Load the NetCDF file
JULES1<- brick("~/Desktop/FireMIP/burned_area_harmonized/JULES-Inferno.BA.95.144.1982.2013.30days.nc", varname = "BA")

# Extract the months (assuming 12 layers, one for each month)
time <- seq(as.Date("2005-01-01"), as.Date("2011-12-01"), by="month")
# Extract the names (dates) of the layers
layer_names <- names(JULES1)
# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names), format="%Y.%m.%d")

# Define the date range
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-01")

# Find the indices of the layers that fall within the date range
JULES1_month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_JULES1 <- JULES1[[JULES1_month]]

# Convert raster to data frame for ggplot
JULES1_df <- as.data.frame(extracted_layers_JULES1 , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(JULES1_df), value = TRUE)
  sum_result <- rowSums(JULES1_df[cols_to_sum])
  new_column_name <- paste0("JULES_sum_", year)
  JULES1_df[[new_column_name]] <- sum_result
}

# use multi-mean to calculate JULES_avg_2005_2011
JULES1_df <- JULES1_df %>%
  mutate(JULES_avg_2005_2011 = rowMeans(select(., JULES_sum_2005:JULES_sum_2011), na.rm = TRUE))

# colnames(JULES_df) <- c("longitude", "latitude")
longitude <- JULES1_df$x
latitude <- JULES1_df$y


JULES1_df$Burnt_Fraction_Category <- cut(
  JULES1_df $JULES_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)

J <- ggplot(data = JULES1_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +  
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) + # Add the world map with borders
  labs(title = "JULES1", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),  
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines


J  <- J + annotate("text", x = -130, y = -50, label = "JULES1", size = 5, fontface = "bold")

print(J)


######################## LPJG-SIMF, Spatial resolution is 2.500000 1.894737#####################################################
LPJG_SIMF1 <- brick("~/Desktop/FireMIP/burned_area_harmonized/LPJ-GUESS-SIMFIRE.BA.95.144.1982.2013.30days.nc", varname = "BA")

# Extract the months (assuming 12 layers, one for each month)
time <- seq(as.Date("2005-01-01"), as.Date("2011-12-01"), by="month")
# Extract the names (dates) of the layers
layer_names <- names(LPJG_SIMF1)

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names), format="%Y.%m.%d")

# Define the date range
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-01")

# Find the indices of the layers that fall within the date range
LPJG_SIMF1_month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_LPJG_SIMF1 <- LPJG_SIMF1[[LPJG_SIMF1_month]]

# Convert raster to data frame for ggplot
LPJG_SIMF1_df <- as.data.frame(extracted_layers_LPJG_SIMF1 , xy = TRUE)


years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(LPJG_SIMF1_df), value = TRUE)
  sum_result <- rowSums(LPJG_SIMF1_df[cols_to_sum])
  new_column_name <- paste0("LPJG_SIMF_sum_", year)
  LPJG_SIMF1_df[[new_column_name]] <- sum_result
}


# colnames(JULES_df) <- c("longitude", "latitude")
longitude <- LPJG_SIMF1_df$x
latitude <- LPJG_SIMF1_df$y

# use multi-mean to calculate JULES_avg_2005_2011
LPJG_SIMF1_df <- LPJG_SIMF1_df %>%
  mutate(LPJG_SIMF_avg_2005_2011 = rowMeans(select(., LPJG_SIMF_sum_2005:LPJG_SIMF_sum_2011), na.rm = TRUE))


LPJG_SIMF1_df$Burnt_Fraction_Category <- cut(
  LPJG_SIMF1_df $LPJG_SIMF_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
LPJSIMF1 <- ggplot(data = LPJG_SIMF1_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +  
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "LPJ SIMF1", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none") 


LPJSIMF1 <- LPJSIMF1 + annotate("text", x = -130, y = -50, label = "LPJ SIMF1", size = 5, fontface = "bold")

print(LPJSIMF1)

ggsave("~/Desktop/FireMIP/totoal_diagrams/LPJSIMF1.png", plot = LPJSIMF1, width = 10, height = 8, dpi = 300)
##########################LPJG-SPITF, Spatial resolution is 2.500000 1.894737############################################################
# Load the NetCDF file
LPJG_SPITF1<- brick("~/Desktop/FireMIP/burned_area_harmonized/LPJ-GUESS-SPITFIRE.BA.95.144.1982.2013.30days.nc", varname = "BA")

# Extract the names (dates) of the layers
layer_names <- names(LPJG_SPITF1)

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names), format="%Y.%m.%d")

# Define the date range
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-01")

# Find the indices of the layers that fall within the date range
LPJG_SPITF1_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_LPJG_SPITF1 <- LPJG_SPITF1[[LPJG_SPITF1_month]]

# Convert raster to data frame for ggplot
LPJG_SPITF1_df <- as.data.frame(extracted_layers_LPJG_SPITF1 , xy = TRUE)

dim(LPJG_SPITF1_df)
# 创建一个包含年份的向量
years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(LPJG_SPITF1_df), value = TRUE)
  sum_result <- rowSums(LPJG_SPITF1_df[cols_to_sum])
  new_column_name <- paste0("LPJG_SPITF_sum_", year)
  LPJG_SPITF1_df[[new_column_name]] <- sum_result
}

# colnames(JULES_df) <- c("longitude", "latitude")
longitude <- LPJG_SPITF1_df$x
latitude <- LPJG_SPITF1_df$y

# use multi-mean to calculate LPJG_SPITF_avg_2005_2011
LPJG_SPITF1_df <- LPJG_SPITF1_df %>%
  mutate(LPJG_SPITF_avg_2005_2011 = rowMeans(select(., LPJG_SPITF_sum_2005:LPJG_SPITF_sum_2011), na.rm = TRUE))


LPJG_SPITF1_df$Burnt_Fraction_Category <- cut(
  LPJG_SPITF1_df$LPJG_SPITF_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
LPJGSPITF <- ggplot(data = LPJG_SPITF1_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +  
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "LPJG SPITF1", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none") 

LPJGSPITF <- LPJGSPITF + annotate("text", x = -125, y = -50, label = "LPJG SPITF1", size = 5, fontface = "bold")

print(LPJGSPITF)

######################## ORCHIDEE, Spatial resolution is 2.500000 1.894737#####################################################
# Load the NetCDF file
ORCHIDEE1 <- brick("~/Desktop/FireMIP/burned_area_harmonized/ORCHIDEE.BA.95.144.1982.2013.30days.nc", varname = "BA")

# Extract the names (dates) of the layers
layer_names <- names(ORCHIDEE1)

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names), format="%Y.%m.%d")

# Define the date range
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-01")

# Find the indices of the layers that fall within the date range
ORCHIDEE1_month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_ORCHIDEE1 <- ORCHIDEE1[[ORCHIDEE1_month]]

# Convert raster to data frame for ggplot
ORCHIDEE1_df <- as.data.frame(extracted_layers_ORCHIDEE1 , xy = TRUE)
years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(ORCHIDEE1_df), value = TRUE)
  sum_result <- rowSums(ORCHIDEE1_df[cols_to_sum])
  new_column_name <- paste0("ORCHIDEE_sum_", year)
  ORCHIDEE1_df[[new_column_name]] <- sum_result
}



# colnames(JULES_df) <- c("longitude", "latitude")
longitude <- ORCHIDEE1_df$x
latitude <- ORCHIDEE1_df$y

# use multi-mean to calculate ORCHIDEE_avg_2005_2011
ORCHIDEE1_df <- ORCHIDEE1_df %>%
  mutate(ORCHIDEE_avg_2005_2011 = rowMeans(select(., ORCHIDEE_sum_2005:ORCHIDEE_sum_2011), na.rm = TRUE))

################ plots for ORCHIDEE_avg_2005_2011
# Convert the continuous variable into a factor with predefined categories
ORCHIDEE1_df$Burnt_Fraction_Category <- cut(
  ORCHIDEE1_df$ORCHIDEE_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
O <- ggplot(data = ORCHIDEE1_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") + 
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "ORCHIDEE1", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  


O <- O + annotate("text", x = -125, y = -50, label = "ORCHIDEE1", size = 5, fontface = "bold")

print(O)

ggsave("~/Desktop/FireMIP/totoal_diagrams/O.png", plot = O, width = 10, height = 8, dpi = 300)
  
###################### FireMIPv3##############FireMIPv3####################FireMIPv3##########
################################JULES#################JULES###########################################
JULESfiles <- list.files(path='./Data/JULES', pattern="(gswp3-w5e5).*\\.nc$", full.names=TRUE)
JULES3 <- NULL
for (i in 1:14) {
  temp_brick1 <- brick(JULESfiles[i])
  if (is.null(JULES3)) {
    JULES3 <- temp_brick1  # 如果是第一次加载，直接赋值
  } else {
    JULES3 <- stack(JULES3, temp_brick1)  # 否则使用 stack 合并
  }
}

layer_names3<- names(JULES3)

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names3), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
JULES3_month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_JULES3  <- JULES3[[JULES3_month]]

#resample
res_JULES3<-resample(extracted_layers_JULES3, JULES1, method="bilinear")

# Convert raster to data frame for ggplot
JULES3_df <- as.data.frame(res_JULES3 , xy = TRUE)

# 创建一个包含年份的向量
years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(JULES3_df), value = TRUE)
  # 计算这些列的和
  sum_result <- rowSums(JULES3_df[cols_to_sum])
  # 动态为每个年份创建新列，存储求和结果
  new_column_name <- paste0("JULES_sum_", year)
  JULES3_df[[new_column_name]] <- sum_result
}

longitude <- JULES3_df$x
latitude <- JULES3_df$y

# use multi-mean to calculate LPJG_SPITF_avg_2005_2011
JULES3_df <- JULES3_df %>%
  mutate(JULES_avg_2005_2011 = rowMeans(select(., JULES_sum_2005:JULES_sum_2011), na.rm = TRUE)/1400)


# Convert the continuous variable into a factor with predefined categories
JULES3_df$Burnt_Fraction_Category <- cut(
  JULES3_df$JULES_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
J3 <- ggplot(data = JULES3_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "JULES3", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() +
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines


J3  <- J3 + annotate("text", x = -130, y = -50, label = "JULES3", size = 5, fontface = "bold")

print(J3)
################################LPJ_SIMF#################LPJ_SIMF###########################################
LPJ_SIMF3 <- brick("~/Desktop/FireMIP/Data/LPJ_SIMF/lpj-guess-simfire-blaze_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")
layer_names1 <- names(LPJ_SIMF3)
layer_dates <- as.Date(sub("X", "", layer_names1), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
LPJ_SIMF3_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_LPJ_SIMF3 <- LPJ_SIMF3[[LPJ_SIMF3_month]]

#resample
res_LPJ_SIMF3<-resample(extracted_layers_LPJ_SIMF3, JULES1, method="bilinear")

# Convert raster to data frame for ggplot
LPJ_SIMF3_df <- as.data.frame(res_LPJ_SIMF3 , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(LPJ_SIMF3_df), value = TRUE)
  sum_result <- rowSums(LPJ_SIMF3_df[cols_to_sum])
  new_column_name <- paste0("LPJ_SIMF_sum_", year)
  LPJ_SIMF3_df[[new_column_name]] <- sum_result
}

longitude <- LPJ_SIMF3_df$x
latitude <- LPJ_SIMF3_df$y

# use multi-mean to calculate LPJG_SPITF_avg_2005_2011
LPJ_SIMF3_df <- LPJ_SIMF3_df %>%
  mutate(LPJ_SIMF_avg_2005_2011 = rowMeans(select(., LPJ_SIMF_sum_2005:LPJ_SIMF_sum_2011), na.rm = TRUE)/100)


# Convert the continuous variable into a factor with predefined categories
LPJ_SIMF3_df$Burnt_Fraction_Category <- cut(
  LPJ_SIMF3_df$LPJ_SIMF_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
LPJSIMF3 <- ggplot(data = LPJ_SIMF3_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") + 
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  labs(title = "LPJ SIMF3", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines

LPJSIMF3 <- LPJSIMF3 + annotate("text", x = -130, y = -50, label = "LPJ SIMF3", size = 5, fontface = "bold")

print(LPJSIMF3)

################################LPJG_SPITF#################LPJG_SPITF###########################################
LPJG_SPITF3 <- brick("~/Desktop/FireMIP/Data/LPJG_SPITF/lpj-guess-spitfire_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")
layer_names1 <- names(LPJG_SPITF3)

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names1), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
LPJG_SPITF3_month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_LPJG_SPITF3 <- LPJG_SPITF3[[LPJG_SPITF3_month]]

#resample
res_LPJG_SPITF3<-resample(extracted_layers_LPJG_SPITF3, JULES1, method="bilinear")

# Convert raster to data frame for ggplot
LPJG_SPITF3_df <- as.data.frame(res_LPJG_SPITF3 , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(LPJG_SPITF3_df), value = TRUE)
  sum_result <- rowSums(LPJG_SPITF3_df[cols_to_sum])
  new_column_name <- paste0("LPJG_SPITF_sum_", year)
  LPJG_SPITF3_df[[new_column_name]] <- sum_result
}

longitude <- LPJG_SPITF3_df$x
latitude <- LPJG_SPITF3_df$y

# use multi-mean to calculate LPJG_SPITF_avg_2005_2011
LPJG_SPITF3_df <- LPJG_SPITF3_df %>%
  mutate(LPJG_SPITF_avg_2005_2011 = rowMeans(select(., LPJG_SPITF_sum_2005:LPJG_SPITF_sum_2011), na.rm = TRUE)/100)

LPJG_SPITF3_df$Burnt_Fraction_Category <- cut(
  LPJG_SPITF3_df$LPJG_SPITF_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
LPJGSPITF3<- ggplot(data = LPJG_SPITF3_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +# Add the world map with borders
  labs(title = "LPJG SPITF3", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none")  # Remove grid lines

LPJGSPITF3 <- LPJGSPITF3 + annotate("text", x = -125, y = -50, label = "LPJG SPITF3", size = 5, fontface = "bold")

print(LPJGSPITF3)

ggsave("~/Desktop/FireMIP/totoal_diagrams/LPJGSPITF3.png", plot = LPJGSPITF3, width = 10, height = 8, dpi = 300)

################################ORCHIDEE#################ORCHIDEE###########################################
ORCHIDEEfiles <- list.files(path='./Data/ORCHIDEE', pattern="(gswp3-w5e5).*\\.nc$", full.names=TRUE)
O3_1 <- brick("~/Desktop/FireMIP/Data/ORCHIDEE/orchidee-mict_gswp3-w5e5_obsclim_histsoc_1901co2_burntarea-total_global_monthly_1901_2019.nc")
O3_2 <- brick("~/Desktop/FireMIP/Data/ORCHIDEE/orchidee-mict_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")


print(ORCHIDEEfiles)
### ORCHIDEE_brick1 <- stack(ORCHIDEEfiles[1:3]) #这个方式和下面的方式两者效果相同，只是实现方式不同
ORCHIDEE3 <- NULL
for (i in 1:2) {
  print(paste("Loading file:", ORCHIDEEfiles[i]))  # Debugging output
  temp_brick <- brick(ORCHIDEEfiles[i])
  
  if (is.null(ORCHIDEE3)) {
    ORCHIDEE3 <- temp_brick
  } else {
    ORCHIDEE3 <- stack(ORCHIDEE3, temp_brick)
  }
}

layer_names2<- names(ORCHIDEE3)

layer_names4<- names(O3_1 ) 
layer_names5<- names(O3_2 )

# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names2), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
ORCHIDEE3_month<- which(layer_dates >= start_date & layer_dates <= end_date)

layer_dates <- as.Date(sub("X", "", layer_names4), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
O3_1month<- which(layer_dates >= start_date & layer_dates <= end_date)

layer_dates <- as.Date(sub("X", "", layer_names5), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
O3_2month<- which(layer_dates >= start_date & layer_dates <= end_date)

# Extract the layers that match the date range
extracted_layers_ORCHIDEE3  <- ORCHIDEE3[[ORCHIDEE3_month]]

extracted_layers_O3_1  <- O3_1[[O3_1month]]
extracted_layers_O3_2  <- O3_2[[O3_2month]]
#resample
res_ORCHIDEE3<-resample(extracted_layers_ORCHIDEE3, JULES1, method="bilinear")

res_O3_1<-resample(extracted_layers_O3_1, JULES1, method="bilinear")
res_O3_2 <-resample(extracted_layers_O3_2 , JULES1, method="bilinear")

# Convert raster to data frame for ggplot
ORCHIDEE3_df <- as.data.frame(res_ORCHIDEE3 , xy = TRUE)
O3_1df <- as.data.frame(res_O3_1 , xy = TRUE)
O3_2df <- as.data.frame(res_O3_2 , xy = TRUE)

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(ORCHIDEE3_df), value = TRUE)
  sum_result <- rowSums(ORCHIDEE3_df[cols_to_sum])
  new_column_name <- paste0("ORCHIDEE_sum_", year)
  ORCHIDEE3_df[[new_column_name]] <- sum_result
}

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(O3_1df), value = TRUE)
  sum_result <- rowSums(O3_1df[cols_to_sum])
  new_column_name <- paste0("ORCHIDEE_sum_", year)
  O3_1df[[new_column_name]] <- sum_result
}

years <- 2005:2011 
for (year in years) {
  cols_to_sum <- grep(paste0("^X", year, "\\."), names(O3_2df), value = TRUE)
  sum_result <- rowSums(O3_2df[cols_to_sum])
  new_column_name <- paste0("ORCHIDEE_sum_", year)
  O3_2df[[new_column_name]] <- sum_result
}


longitude <- ORCHIDEE3_df$x
latitude <- ORCHIDEE3_df$y


longitude <- O3_1df$x
latitude <- O3_1df$y

longitude <- O3_2df$x
latitude <- O3_2df$y
# use multi-mean to calculate LPJG_SPITF_avg_2005_2011
ORCHIDEE3_df <- ORCHIDEE3_df %>%
  mutate(ORCHIDEE_avg_2005_2011 = rowMeans(select(., ORCHIDEE_sum_2005:ORCHIDEE_sum_2011), na.rm = TRUE)/200)

O3_1df <- O3_1df%>%
  mutate(ORCHIDEE_avg_2005_2011 = rowMeans(select(., ORCHIDEE_sum_2005:ORCHIDEE_sum_2011), na.rm = TRUE)/100)

O3_2df <- O3_2df%>%
  mutate(ORCHIDEE_avg_2005_2011 = rowMeans(select(., ORCHIDEE_sum_2005:ORCHIDEE_sum_2011), na.rm = TRUE)/100)

# Convert the continuous variable into a factor with predefined categories
ORCHIDEE3_df$Burnt_Fraction_Category <- cut(
  ORCHIDEE3_df$ORCHIDEE_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
O3 <- ggplot(data = ORCHIDEE3_df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_bw() +
  xlab("Longitude") + ylab("Latitude") +
  labs(title = "ORCHIDEE3", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none") 

O3 <- O3 + annotate("text", x = -125, y = -50, label = "ORCHIDEE3", size = 5, fontface = "bold")

print(O3)

ggsave("~/Desktop/FireMIP/totoal_diagrams/O3.png", plot = O3, width = 10, height = 8, dpi = 300)


O3_1df$Burnt_Fraction_Category <- cut(
  O3_1df$ORCHIDEE_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
O31 <- ggplot(data = O3_1df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_bw() +
  xlab("Longitude") + ylab("Latitude") +
  labs(title = "O31", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none") 
print(O31)

O31 <- O31 + annotate("text", x = -125, y = -50, label = "O3_1", size = 3, fontface = "bold")

print(O31)
ggsave("~/Desktop/FireMIP/totoal_diagrams/O3_1.png", plot = O31, width = 10, height = 8, dpi = 300)



O3_2df$Burnt_Fraction_Category <- cut(
  O3_2df$ORCHIDEE_avg_2005_2011,
  breaks = c(0, 0.01, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, Inf),
  labels = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
             "0.6", "0.7", ">0.7"),
  include.lowest = TRUE
)
O32 <- ggplot(data = O3_2df) + 
  geom_tile(aes(x = longitude, y = latitude, fill = Burnt_Fraction_Category)) +  # Create a tile plot using longitude and latitude
  scale_fill_manual(
    name = "Burnt Fraction (yr−1)",
    breaks = c("<0.01", "0.1", "0.2", "0.3", "0.4", "0.5", 
               "0.6", "0.7", ">0.7"),
    values = c("<0.01" = "white", 
               "0.1" = "#FEE5D9", 
               "0.2" = "peachpuff", 
               "0.3" = "salmon1", 
               "0.4" = "chocolate1", 
               "0.5" = "orange", 
               "0.6" = "red1", 
               "0.7" = "orangered3", 
               ">0.7" = "red4"),
    na.value = "white"
  ) + 
  geom_sf(data = world, fill = NA, color = "grey50") +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_bw() +
  xlab("Longitude") + ylab("Latitude") +
  labs(title = "O32", fill = "Burnt Fraction(yr−1)") +  # Set the title and fill label
  theme_minimal() + 
  theme_bw()+# Minimal theme for better visualization
  theme(axis.text = element_blank(),  # Remove axis labels
        axis.ticks = element_blank(),  # Remove axis ticks
        panel.grid = element_blank(),
        plot.title = element_blank(),
        axis.title.x = element_blank(), 
        axis.title.y = element_blank(),
        legend.position = "none") 
print(O32)

O32 <- O32 + annotate("text", x = -125, y = -50, label = "O3_2", size = 3, fontface = "bold")


ggsave("~/Desktop/FireMIP/totoal_diagrams/O3_2.png", plot = O32, width = 10, height = 8, dpi = 300)
#######################ggarange###########ggarange#########################ggarange#################
n <- ggarrange(
  G4, J, J3, G4s, LPJSIMF1, LPJSIMF3, MODIS,
  LPJGSPITF, LPJGSPITF3, MERIS, O, O3, M6,
  ncol = 3,
  nrow = 5,
  common.legend = TRUE,
  legend = "none",  
  align = "hv"
)

# 拼接网格图和箭头 legend（纵向排列）
final_plot <- ggarrange(
  n,
  make_arrow_legend_equal_width(),  # 色带箭头图
  ncol = 1,
  heights = c(1, 0.12)  # 控制图例高度
)

# 显示
print(final_plot)


ggsave("~/Desktop/FireMIP/6.png", plot = final_plot, width = 4, height = 6, dpi = 300)
       
##########new!!!!
library(cowplot)
library(grid)

# 1. 清除每个子图边距
all_plots <- list(G4, J, J3, G4s, LPJSIMF1, LPJSIMF3, MODIS, 
                 LPJGSPITF, LPJGSPITF3, MERIS, O, O3, M6)

all_plots <- lapply(all_plots, function(p) {
  p + theme(plot.margin = unit(c(0, 0, 0, 0), "cm"))
})

# 2. 拼接主图阵（无缝）
grid_plot <- plot_grid(plotlist = all_plots,
                       ncol = 3,
                       nrow = 5,
                       align = "hv",
                       rel_widths = c(1, 1, 1),
                       rel_heights = rep(1, 5))

# 3. 添加统一 legend
legend_plot <- make_arrow_legend_equal_width()

# 4. 拼接主图阵和 legend
final_plot <- plot_grid(grid_plot, legend_plot,
                        ncol = 1,
                        rel_heights = c(1, 0.07),
                        align = "v")

ggsave("~/Desktop/FireMIP/2.png", final_plot, width = 17, height = 14, dpi = 500,bg="white")

ggsave("~/Desktop/FireMIP/1.png", final_plot, width = 13, height = 10, dpi = 500,bg="white")














# ggsave("~/Desktop/FireMIP/2.png", plot = n, width = 9, height = 6, dpi = 300)

