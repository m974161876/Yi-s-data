library(sp)
library(ncdf4) # package for netcdf manipulation
library(raster) # package for raster manipulation
library(terra)
library(dplyr) 
library(raster)
library(ncdf4)
library(lubridate)
library(ggpubr)
library(patchwork)
library(dplyr)
library(gridExtra)
library(simplecolors)

#### GFED4
GFED4_brick <- brick("~/Desktop/FireMIP/rCLM/GFED4.fBA.95.144.2005.2011.30days.nc")

GFED4_rast <- rast(GFED4_brick)

G4_area_ha <- cellSize(GFED4_rast[[1]], unit = "ha")
names(G4_area_ha) <- "cell_area_ha"

GFED4_full <- c(GFED4_rast, G4_area_ha)
GFED4_be <- as.data.frame(GFED4_full, xy = TRUE)

colnames(GFED4_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(GFED4_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  GFED4_be[[new_col]] <- GFED4_be[[col]] * GFED4_be$cell_area_ha
}

burned_ha_cols <- paste0(burned_cols, "_ha")
GFED4_ma <- GFED4_be[, c("lon", "lat", burned_ha_cols)]

write.csv(GFED4_ma, "~/Desktop/FireMIP/Benchmarking_2005/GFED4_burned_area_ha_2005_2011.csv", row.names = FALSE)

####GFED4s
GFED4s_brick <- brick("~/Desktop/FireMIP/rCLM/GFED4s.fBA.95.144.2005.2011.30days.nc")
GFED4s_rast <- rast(GFED4s_brick)

G4s_area_ha <- cellSize(GFED4s_rast[[1]], unit = "ha")
names(G4s_area_ha) <- "cell_area_ha"

GFED4s_full <- c(GFED4s_rast, G4s_area_ha)
GFED4s_be <- as.data.frame(GFED4s_full, xy = TRUE)
colnames(GFED4s_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(GFED4s_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  GFED4s_be[[new_col]] <- GFED4s_be[[col]] * GFED4s_be$cell_area_ha
}

burned_ha_cols <- paste0(burned_cols, "_ha")
GFED4s_ma <- GFED4s_be[, c("lon", "lat", burned_ha_cols)]
dim(GFED4s_ma)

write.csv(GFED4s_ma, "~/Desktop/FireMIP/Benchmarking_2005/GFED4s_burned_area_ha_2005_2011.csv", row.names = FALSE)

#####
CCI_MERIS_brick <- brick("~/Desktop/FireMIP/rCLM/Fire_cci.fBA.95.144.2005.2011.30days.nc")
CCI_MERIS_rast <- rast(CCI_MERIS_brick)

# 计算每个栅格单元格的面积（单位：公顷）
CMM_area_ha <- cellSize(CCI_MERIS_rast[[1]], unit = "ha")
names(CMM_area_ha) <- "cell_area_ha"

# 合并数据
CCI_MERIS_full <- c(CCI_MERIS_rast, CMM_area_ha)
CCI_MERIS_be <- as.data.frame(CCI_MERIS_full, xy = TRUE)
colnames(CCI_MERIS_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(CCI_MERIS_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  CCI_MERIS_be[[new_col]] <- CCI_MERIS_be[[col]] * CCI_MERIS_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
CCI_MERIS_ma <- CCI_MERIS_be[, c("lon", "lat", burned_ha_cols)]

# 保存为 CSV 文件
write.csv(CCI_MERIS_ma, "~/Desktop/FireMIP/Benchmarking_2005/CCI_MERIS_burned_area_ha_2005_2011.csv", row.names = FALSE)

#####CCI MODIS 
CCI_MODIS_brick <- brick("~/Desktop/FireMIP/rCLM/Fire_cciV5.fBA.95.144.2005.2011.30days.nc")
CCI_MODIS_rast <- rast(CCI_MODIS_brick)

# 计算每个栅格单元格的面积（单位：公顷）
CMD_area_ha <- cellSize(CCI_MODIS_rast[[1]], unit = "ha")
names(CMD_area_ha) <- "cell_area_ha"

# 合并数据
CCI_MODIS_full <- c(CCI_MODIS_rast, CMD_area_ha)
CCI_MODIS_be <- as.data.frame(CCI_MODIS_full, xy = TRUE)
colnames(CCI_MODIS_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(CCI_MODIS_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  CCI_MODIS_be[[new_col]] <- CCI_MODIS_be[[col]] * CCI_MODIS_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
CCI_MODIS_ma <- CCI_MODIS_be[, c("lon", "lat", burned_ha_cols)]

# 保存为 CSV 文件
write.csv(CCI_MODIS_ma, "~/Desktop/FireMIP/Benchmarking_2005/CCI_MODIS_burned_area_ha_2005_2011.csv", row.names = FALSE)

#####MCD64C6
MCD64C6 <- brick("~/Desktop/FireMIP/rCLM/MCD64C6.fBA.95.144.2005.2011.30days.nc")

MCD64C6_rast <- rast(MCD64C6)

# 计算每个栅格单元格的面积（单位：公顷）
MCD_area_ha <- cellSize(MCD64C6_rast[[1]], unit = "ha")
names(MCD_area_ha) <- "cell_area_ha"

# 合并数据
MCD64C6_full <- c(MCD64C6_rast, MCD_area_ha)
MCD64C6_be <- as.data.frame(MCD64C6_full, xy = TRUE)
colnames(MCD64C6_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(MCD64C6_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  MCD64C6_be[[new_col]] <- MCD64C6_be[[col]] * MCD64C6_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
MCD64C6_ma <- MCD64C6_be[, c("lon", "lat", burned_ha_cols)]

dim(MCD64C6_ma)
# 保存为 CSV 文件
write.csv(MCD64C6_ma, "~/Desktop/FireMIP/Benchmarking_2005/MCD64C6_burned_area_ha_2005_2011.csv", row.names = FALSE)



#### JULES1
JULES1_brick<- brick("~/Desktop/FireMIP/burned_area_harmonized/JULES-Inferno.BA.95.144.1982.2013.30days.nc")
JULES1_rast <- rast(JULES1_brick)

# Step 3: 计算每个 cell 的面积，单位 hectare（ha）
J1_area_ha <- cellSize(JULES1_rast[[1]], unit = "ha")
names(J1_area_ha) <- "cell_area_ha"

# Step 5: 合并面积层和所有时间层
JULES1_full <- c(JULES1_rast, J1_area_ha)
JULES1_be <- as.data.frame(JULES1_full, xy = TRUE)
dim(JULES1_be)
colnames(JULES1_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(JULES1_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  JULES1_be[[new_col]] <- JULES1_be[[col]] * JULES1_be$cell_area_ha
}


burned_ha_cols <- paste0(burned_cols, "_ha")
JULES1_ma <- JULES1_be[, c("lon", "lat", burned_ha_cols)]

# 保存为 CSV 文件
write.csv(JULES1_ma, "JULES1_burned_area_ha_2005_2011.csv", row.names = FALSE)

####LPJG_SIMF
LPJG_SIMF1_brick <- brick("~/Desktop/FireMIP/burned_area_harmonized/LPJ-GUESS-SIMFIRE.BA.95.144.1982.2013.30days.nc", varname = "BA")
LPJG_SIMF1_rast <- rast(LPJG_SIMF1_brick)

# 计算每个栅格单元格的面积（单位：公顷）
LPJG_area_ha <- cellSize(LPJG_SIMF1_rast[[1]], unit = "ha")
names(LPJG_area_ha) <- "cell_area_ha"

# 合并数据
LPJG_SIMF1_full <- c(LPJG_SIMF1_rast, LPJG_area_ha)
LPJG_SIMF1_be <- as.data.frame(LPJG_SIMF1_full, xy = TRUE)
colnames(LPJG_SIMF1_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(LPJG_SIMF1_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  LPJG_SIMF1_be[[new_col]] <- LPJG_SIMF1_be[[col]] * LPJG_SIMF1_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
LPJG_SIMF1_ma <- LPJG_SIMF1_be[, c("lon", "lat", burned_ha_cols)]

# 保存为 CSV 文件
write.csv(LPJG_SIMF1_ma, "~/Desktop/FireMIP/Benchmarking_2005/LPJG_SIMF1_burned_area_ha_2005_2011.csv", row.names = FALSE)

####LPJG_SPITF1
LPJG_SPITF1_brick<- brick("~/Desktop/FireMIP/burned_area_harmonized/LPJ-GUESS-SPITFIRE.BA.95.144.1982.2013.30days.nc", varname = "BA")
LPJG_SPITF1_rast <- rast(LPJG_SPITF1_brick)

# 计算每个栅格单元格的面积（单位：公顷）
LPJG_area_ha <- cellSize(LPJG_SPITF1_rast[[1]], unit = "ha")
names(LPJG_area_ha) <- "cell_area_ha"

# 合并数据
LPJG_SPITF1_full <- c(LPJG_SPITF1_rast, LPJG_area_ha)
LPJG_SPITF1_be <- as.data.frame(LPJG_SPITF1_full, xy = TRUE)
colnames(LPJG_SPITF1_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(LPJG_SPITF1_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  LPJG_SPITF1_be[[new_col]] <- LPJG_SPITF1_be[[col]] * LPJG_SPITF1_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
LPJG_SPITF1_ma <- LPJG_SPITF1_be[, c("lon", "lat", burned_ha_cols)]


# 保存为 CSV 文件
write.csv(LPJG_SPITF1_ma, "~/Desktop/FireMIP/Benchmarking_2005/LPJG_SPITF1_burned_area_ha_2005_2011.csv", row.names = FALSE)

####ORCHIDEE1
ORCHIDEE1_brick <- brick("~/Desktop/FireMIP/burned_area_harmonized/ORCHIDEE.BA.95.144.1982.2013.30days.nc", varname = "BA")
ORCHIDEE1_rast <- rast(ORCHIDEE1_brick)
# 计算每个栅格单元格的面积（单位：公顷）
ORCHIDEE_area_ha <- cellSize(ORCHIDEE1_rast[[1]], unit = "ha")
names(ORCHIDEE_area_ha) <- "cell_area_ha"

# 合并数据
ORCHIDEE1_full <- c(ORCHIDEE1_rast, ORCHIDEE_area_ha)
ORCHIDEE1_be <- as.data.frame(ORCHIDEE1_full, xy = TRUE)
colnames(ORCHIDEE1_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(ORCHIDEE1_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  ORCHIDEE1_be[[new_col]] <- ORCHIDEE1_be[[col]] * ORCHIDEE1_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
ORCHIDEE1_ma <- ORCHIDEE1_be[, c("lon", "lat", burned_ha_cols)]

# 保存为 CSV 文件
write.csv(ORCHIDEE1_ma, "~/Desktop/FireMIP/Benchmarking_2005/ORCHIDEE1_burned_area_ha_2005_2011.csv", row.names = FALSE)







####JULES3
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
res_JULES3<-resample(extracted_layers_JULES3, JULES1_brick, method="bilinear")

######test
J3_1 <- brick("~/Desktop/FireMIP/Data/JULES/jules-inferno-vn6p3_gswp3-w5e5_obsclim_histsoc_default_burntarea-bdldcd_global_monthly_1901_2019.nc")
layer_names5 <- names(J3_1)
# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names5), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
J3_1_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_J3_1 <- J3_1[[J3_1_month]]

df15<-as.data.frame(extracted_layers_J3_1,xy=TRUE)

#resample
JULES3_1<-resample(extracted_layers_J3_1, JULES1_brick, method="bilinear")


x_min <- min(df12$x)
x_max <- max(df12$x)
y_min <- min(df12$y)
y_max <- max(df12$y)

JULES3_1df <- as.data.frame(JULES3_1, xy = TRUE)


# 除以100 (除lon和lat之外的所有列)
# 仅对数据框中除了x和y以外的列进行除以100的操作
JULES3_1df [, !(names(JULES3_1df ) %in% c("lon", "lat", "x", "y"))] <- 
  JULES3_1df[, !(names(JULES3_1df) %in% c("lon", "lat", "x", "y"))] / 100

JULES3_1_rast <- rast(JULES3_1df)


# 计算每个栅格单元格的面积（单位：公顷）
JULES3_1_area_ha <- cellSize(JULES3_1_rast[[1]], unit = "ha")
names(JULES3_1_area_ha) <- "cell_area_ha"

# 合并数据
JULES3_1_full <- c(JULES3_1_rast, JULES3_1_area_ha)
JULES3_1_be <- as.data.frame(JULES3_1_full,xy=TRUE)

colnames(JULES3_1_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(JULES3_1_be), value = TRUE)
print(dates)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.16" & dates <= "X2011.12.16"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  JULES3_1_be[[new_col]] <- JULES3_1_be[[col]] * JULES3_1_be$cell_area_ha
}


# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
JULES3_1_ma <- JULES3_1_be[, c("lon", "lat", burned_ha_cols)]
dim(JULES3_1_ma )





###LPJ_SIMF3
#初步处理数据
LPJ_SIMF3 <- brick("~/Desktop/FireMIP/Data/LPJ_SIMF/lpj-guess-simfire-blaze_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")

layer_names1 <- names(LPJ_SIMF3)
layer_dates <- as.Date(sub("X", "", layer_names1), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
LPJ_SIMF3_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_LPJ_SIMF3<- LPJ_SIMF3[[LPJ_SIMF3_month]]

df13 <- as.data.frame(extracted_layers_LPJ_SIMF3,xy=TRUE)
#resample
res_LPJ_SIMF3<-resample(extracted_layers_LPJ_SIMF3, JULES1_brick, method="bilinear")

LPJ_SIMF3_df <- as.data.frame(res_LPJ_SIMF3, xy = TRUE)

# 除以100 (除lon和lat之外的所有列)
LPJ_SIMF3_df[, !(names(LPJ_SIMF3_df) %in% c("lon", "lat","x","y"))] <- 
  LPJ_SIMF3_df[, !(names(LPJ_SIMF3_df) %in% c("lon", "lat","x","y"))] / 100


res_LPJ_SIMF3_rast <- rast(LPJ_SIMF3_df)

# 计算每个栅格单元格的面积（单位：公顷）
LPJ_SIMF3_area_ha <- cellSize(res_LPJ_SIMF3_rast[[1]], unit = "ha")
names(LPJ_SIMF3_area_ha) <- "cell_area_ha"

# 合并数据
LPJ_SIMF3_full <- c(res_LPJ_SIMF3_rast, LPJ_SIMF3_area_ha)
LPJ_SIMF3_be <- as.data.frame(LPJ_SIMF3_full, xy = TRUE)

dim(LPJ_SIMF3_be)
colnames(LPJ_SIMF3_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(LPJ_SIMF3_be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.16" & dates <= "X2011.12.16"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  LPJ_SIMF3_be[[new_col]] <- LPJ_SIMF3_be[[col]] * LPJ_SIMF3_be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
LPJ_SIMF3_ma <- LPJ_SIMF3_be[, c("lon", "lat", burned_ha_cols)]
dim(LPJ_SIMF3_ma)

# 保存为 CSV 文件
write.csv(LPJ_SIMF3_ma, "~/Desktop/FireMIP/Benchmarking_2005/LPJ_SIMF3_burned_area_ha_2005_2011.csv", row.names = FALSE)


####LPJG_SPITF3 
LPJG_SPITF3 <- brick("~/Desktop/FireMIP/Data/LPJG_SPITF/lpj-guess-spitfire_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")
layer_names1 <- names(LPJG_SPITF3)
# Convert the names to Date format (assuming the names are in 'XYYYY.MM.DD' format)
layer_dates <- as.Date(sub("X", "", layer_names1), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
LPJG_SPITF3_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_LPJG_SPITF3 <- LPJG_SPITF3[[LPJG_SPITF3_month]]

df12<-as.data.frame(extracted_layers_LPJG_SPITF3,xy=TRUE)

#resample
SPITF3<-resample(extracted_layers_LPJG_SPITF3, JULES1_brick, method="bilinear")


x_min <- min(df12$x)
x_max <- max(df12$x)
y_min <- min(df12$y)
y_max <- max(df12$y)

SPITF3_df <- as.data.frame(SPITF3, xy = TRUE)


# 除以100 (除lon和lat之外的所有列)
# 仅对数据框中除了x和y以外的列进行除以100的操作
SPITF3_df[, !(names(SPITF3_df) %in% c("lon", "lat", "x", "y"))] <- 
  SPITF3_df[, !(names(SPITF3_df) %in% c("lon", "lat", "x", "y"))] / 100


LPJG_SPITF3_rast <- rast(SPITF3_df)


# 计算每个栅格单元格的面积（单位：公顷）
LPJG_SPITF3_area_ha <- cellSize(LPJG_SPITF3_rast[[1]], unit = "ha")
names(LPJG_SPITF3_area_ha) <- "cell_area_ha"

# 合并数据
LPJG_SPITF3_full <- c(LPJG_SPITF3_rast, LPJG_SPITF3_area_ha)
LPJG_SPITF3_be <- as.data.frame(LPJG_SPITF3_full,xy=TRUE)

colnames(LPJG_SPITF3_be)[1:2] <- c("lon", "lat")  # 可选改为 x, y

# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(LPJG_SPITF3_be), value = TRUE)
print(dates)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.16" & dates <= "X2011.12.16"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  LPJG_SPITF3_be[[new_col]] <- LPJG_SPITF3_be[[col]] * LPJG_SPITF3_be$cell_area_ha
}


# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
LPJG_SPITF3_ma <- LPJG_SPITF3_be[, c("lon", "lat", burned_ha_cols)]
dim(LPJG_SPITF3_ma )

# 保存为 CSV 文件
write.csv(res_LPJG_SPITF3_ma, "~/Desktop/FireMIP/LPJG_SPITF3_burned_area_ha_2005_2011.csv", row.names = FALSE)






####ORCHIDEE
ORCHIDEEfiles <- list.files(path='./Data/ORCHIDEE', pattern="(gswp3-w5e5).*\\.nc$", full.names=TRUE)
ORCHIDEE3 <- NULL
for (i in 1:2) {
  print(paste("加载文件:", ORCHIDEEfiles[i]))
  temp_brick <- brick(ORCHIDEEfiles[i])
  ORCHIDEE3 <- if (is.null(ORCHIDEE3)) temp_brick else stack(ORCHIDEE3, temp_brick)
}

# Step 2: 提取时间
layer_names2 <- names(ORCHIDEE3)
layer_dates_ORCHIDEE <- as.Date(sub("X", "", layer_names2), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
ORCHIDEE3_month <- which(layer_dates_ORCHIDEE >= start_date & layer_dates_ORCHIDEE <= end_date)

extracted_layers_ORCHIDEE3 <- ORCHIDEE3[[ORCHIDEE3_month]]

# Step 3: 重采样到 JULES1_brick 的分辨率
# 确保 JULES1_brick 已正确定义
O3 <- resample(extracted_layers_ORCHIDEE3, JULES1_brick, method="bilinear")
O3_df <-as.data.frame(O3,xy=TRUE)

O3_df [, !(names(O3_df ) %in% c("lon", "lat"))] <- 
  O3_df [, !(names(O3_df ) %in% c("lon", "lat"))] / 100



# output_file <- "~/Desktop/FireMIP/res_ORCHIDEE3.nc"
# writeRaster(res_ORCHIDEE3, output_file, format = "CDF", overwrite = TRUE)
##############
O3_brick <- brick("~/Desktop/FireMIP/res_ORCHIDEE3.nc")
if (length(names(res_ORCHIDEE3)) == length(names(O3_brick))) {
  # 将 O3_brick 的图层名称设置为 res_ORCHIDEE3 的图层名称
  names(O3_brick) <- names(res_ORCHIDEE3)
} else {
  stop("两个栅格图层数量不同，无法同步图层名称")
}


#################### new!!!!
O3_1brick <- brick("~/Desktop/FireMIP/Data/ORCHIDEE/orchidee-mict_gswp3-w5e5_obsclim_histsoc_1901co2_burntarea-total_global_monthly_1901_2019.nc")
O3_2brick <- brick("~/Desktop/FireMIP/Data/ORCHIDEE/orchidee-mict_gswp3-w5e5_obsclim_histsoc_default_burntarea-total_global_monthly_1901_2019.nc")
layer_names2 <-O3_1brick
layers_names4<-O3_2brick

layer_dates <- as.Date(sub("X", "", layer_names1), format="%Y.%m.%d")
start_date <- as.Date("2005-01-01")
end_date <- as.Date("2011-12-16")
O3_1_month<- which(layer_dates >= start_date & layer_dates <= end_date)
O3_2_month<- which(layer_dates >= start_date & layer_dates <= end_date)
# Extract the layers that match the date range
extracted_layers_O3_1<- O3_1brick[[O3_1_month]]
extracted_layers_O3_2<- O3_2brick[[O3_2_month]]


df14<- as.data.frame(extracted_layers_O3_1,xy=TRUE)

O3_1<-resample(extracted_layers_O3_1,JULES1_brick,method="bilinear")
O3_2<-resample(extracted_layers_O3_2,JULES1_brick,method="bilinear")

O3_1df<-as.data.frame(O3_1,xy=TRUE)
O3_2df<-as.data.frame(O3_2,xy=TRUE)

O3_1df [, !(names(O3_1df ) %in% c("lon", "lat","x","y"))] <- 
  O3_1df [, !(names(O3_1df ) %in% c("lon", "lat","x","y"))] / 100
O3_2df [, !(names(O3_2df ) %in% c("lon", "lat","x","y"))] <- 
  O3_2df [, !(names(O3_2df ) %in% c("lon", "lat","x","y"))] / 100


O3_1rast <- rast(O3_1df)
O3_2rast <- rast(O3_2df)

# Get the cell size in hectares
O3_1area_ha <- cellSize(O3_1rast[[1]], unit = "ha")
names(O3_1area_ha) <- "cell_area_ha"

O3_2area_ha <- cellSize(O3_2rast[[1]], unit = "ha")
names(O3_2area_ha) <- "cell_area_ha"

# Merge the cell size with the raster data
O3_1full <- c(O3_1rast, O3_1area_ha)
O3_1be <- as.data.frame(O3_1full, xy = TRUE)

O3_2full <- c(O3_2rast, O3_2area_ha)
O3_2be <- as.data.frame(O3_2full, xy = TRUE)

colnames(O3_1be)[1:2] <- c("lon", "lat")  # 可选改为 x, y
colnames(O3_2be)[1:2] <- c("lon", "lat")  # 可选改为 x, y
# 提取日期列
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(O3_1be), value = TRUE)
dates <- grep("^X(200[5-9]|2010|2011)\\.\\d{2}\\.\\d{2}$", names(O3_2be), value = TRUE)
dates <- sort(dates)
burned_cols <- dates[dates >= "X2005.01.01" & dates <= "X2011.12.01"]

# 计算每个日期的面积（公顷）
for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  O3_1be[[new_col]] <- O3_1be[[col]] * O3_1be$cell_area_ha
}

for (col in burned_cols) {
  new_col <- paste0(col, "_ha")
  O3_2be[[new_col]] <- O3_2be[[col]] * O3_2be$cell_area_ha
}

# 创建最终的数据框
burned_ha_cols <- paste0(burned_cols, "_ha")
O3_1ma <- O3_1be[, c("lon", "lat", burned_ha_cols)]
dim(O3_1ma)


burned_ha_cols <- paste0(burned_cols, "_ha")
O3_2ma <- O3_2be[, c("lon", "lat", burned_ha_cols)]
dim(O3_2ma)
















write.csv(O3_ma, "~/Desktop/FireMIP/Benchmarking_2005/ORCHIDEE3_burned_area_ha_2005_2011.csv", row.names = FALSE)









#############Benchmarking Calculations############
obs_data <- GFED4_ma[, grep("^X", names(GFED4_ma))]  # Selecting time series columns from G4
mod_data <- JULES3_1_ma[, grep("^X", names(JULES3_1_ma))]  # Selecting time series columns from JULES1

# Define the area (weights) for each grid cell (assuming it's constant for simplicity)
# Replace this with actual area data if available
area_weights <- rep(1, nrow(obs_data))  # Modify this if you have actual area weights

# Calculate the mean observation value (to be used in NME calculation)
mean_obs <- colMeans(obs_data, na.rm = TRUE)

# Calculate the NME using the formula
# NME = sum(Ai * |obsi - simi|) / sum(Ai * |obsi - obs|)
calculate_nme <- function(obs_data, mod_data, mean_obs, area_weights) {
  abs_diff <- abs(obs_data - mod_data)  # Absolute difference between observed and modeled data
  mean_diff <- abs(obs_data - mean_obs)  # Absolute difference between observed data and its mean
  
  # Weighted sum of differences
  nme_score <- sum(area_weights * abs_diff, na.rm = TRUE) / sum(area_weights * mean_diff, na.rm = TRUE)
  
  return(nme_score)
}

# Apply the function to calculate NME
nme_result <- calculate_nme(obs_data, mod_data, mean_obs, area_weights)

# Output the result
print(paste("The NME score is:", nme_result))


(0.518120033226493+0.518120033226891)/2
(0.530431258991343+0.530431258990864)/2
(0.515716700888032+0.515716700887782)/2

(0.522588680007+0.522588680006631)/2




################
# 确保数据框的行数一致，这里选择最小的行数
min_rows <- min(nrow(GFED4_ma), nrow(O3_2ma))
GFED4_ma<- GFED4_ma[1:min_rows, ]
O3_2ma <- O3_2ma[1:min_rows, ]

# 选择相同的列（假设你要计算的是时间序列数据列），比如选择以"X"开头的列
obs_data <- GFED4_ma[, grep("^X", names(GFED4_ma))]
mod_data <- O3_2ma[, grep("^X", names(O3_2ma))]

# 确保数据框列数一致
if (ncol(obs_data) != ncol(mod_data)) {
  stop("观察数据和模拟数据的列数不同。")
}

# 定义区域权重（假设是均匀的）
area_weights <- rep(1, nrow(obs_data))

# 计算均值
mean_obs <- colMeans(obs_data, na.rm = TRUE)

# 计算NME
calculate_nme <- function(obs_data, mod_data, mean_obs, area_weights) {
  abs_diff <- abs(obs_data - mod_data)  # 观察值与模拟值之间的绝对差异
  mean_diff <- abs(obs_data - mean_obs)  # 观察值与均值之间的绝对差异
  
  # 加权差异的总和
  nme_score <- sum(area_weights * abs_diff, na.rm = TRUE) / sum(area_weights * mean_diff, na.rm = TRUE)
  
  return(nme_score)
}

# 计算NME
nme_result <- calculate_nme(obs_data, mod_data, mean_obs, area_weights)

# 输出NME结果
print(paste("The NME score is:", nme_result))
