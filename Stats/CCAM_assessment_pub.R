################################################################################
# CCAM assessment stats and plots
#
# Written by Sun Kim (sun.w.kim@uq.edu.au; sun.kim@des.qld.gov.au)
#
################################################################################
### Load packages ####
require(data.table)
require(sqldf)
require(dplyr)
require(sf)
require(terra)
require(ggplot2)
require(ggsci)
require(cowplot)
require(gridExtra)
require(scico)
require(paletteer)
require(legendry)

### Source functions ####
workingDIR <- "..."
dataDIR <- "..."
resultsDIR <- "..."
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

### Figure 1 - CCAM grid resolution plot ####
# Data prep
CCAMgrid <- rast(paste0(dataDIR,"/grid_hist_AUS-10_GISS-E2-1-G_ssp370_r2i1p1f2_CCAM10_mon_196001.nc"))
CCAMgrid_reprojected <- project(CCAMgrid,
                                "+proj=eqc +x_0=0 +y_0=0 +lat_0=0 +lon_0=133")
CCAMgrid_DF <- as.data.frame(CCAMgrid_reprojected, xy=T, na.rm=T)

# Equidistant Cylindrical (Plate Carrée) projection - conversion factor to WGS84
earth_radius <- 6371007
conversion_factor <- 180 / (pi * earth_radius)

# Replace every other label with an empty string
labels <- seq(5,125,5)
labels[c(T, F)] <- ""

# Map plot
CCAMgrid_MapPlot <- ggplot() +
  geom_tile(data=CCAMgrid_DF,
            aes(x=x, y=y, fill=grid)) +
  geom_sf(data=landmask_PacificCentre,
          color='white', fill="transparent") +
  scale_fill_paletteer_binned(name=expression(bold("Grid resolution (km)")),
                              palette="grDevices::SunsetDark",
                              direction=-1,
                              n.breaks=30,
                              labels = labels) +
  geom_rect(aes(xmin=9/conversion_factor, xmax=23/conversion_factor,
                ymin=-25/conversion_factor, ymax=-10/conversion_factor),
            fill=NA, colour='black',
            linewidth=0.8) +
  coord_sf(xlim = c(-180/conversion_factor, 180/conversion_factor),
           ylim = c(-80/conversion_factor, 80/conversion_factor),
           expand=F, clip="on", ndiscr=1000) +
  theme_Publication() +
  theme(legend.position = "bottom", # Place legend at bottom of plot
        legend.key.height = unit(0.6, "cm"), # Fixed height for legend keys
        legend.key.width = unit(1, "npc"), # Set to width of plot
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        plot.margin = unit(c(0,0,0,0), "lines")) +
  guides(fill = guide_colourbar(barwidth = unit(0.85, "npc"), 
                                barheight = unit(1, "cm"),
                                title.position = "bottom",
                                title.hjust = 0.5,
                                label.position = "bottom",
                                label.hjust = 0.5)) +
  ggtitle("a")

# GBR management regions - Subplot B
GBR_regions2 <- GBR_regions
GBR_regions2$Regional_u <- factor(GBR_regions2$Regional_u,
                                  levels=c("Cairns/Cooktown Management Area",
                                           "Far Northern Management Area",
                                           "Mackay/Capricorn Management Area",
                                           "Townsville/Whitsunday Management Area"),
                                  labels=c("CC",
                                           "FNQ",
                                           "MC",
                                           "TW"))

GBR_regions_centroids <- st_centroid(GBR_regions2)

ManagementAreasPlot <- ggplot() +
  geom_sf(data = GBR_regions2['Regional_u'],
          fill='transparent',
          linetype = 2, linewidth = 1) +
  geom_sf(data = land_mask) +
  geom_sf_text(data = GBR_regions_centroids, aes(label = Regional_u), size = 3) +
  geom_rect(aes(xmin=148.5, xmax=149.5,
                ymin=-21, ymax=-19.8),
            fill=NA, colour='red',
            linewidth=0.8) +
  coord_sf(xlim = c(141, 155), ylim = c(-25, -10)) +
  # coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0), 
                     breaks=c(142,144,146,148,150,152,154),
                     labels=c("142°E","","","148°E","","","154°E")) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('b')


# GBRMPA zones - Subplot C
GBRMPA2 <- GBRMPA[!GBRMPA$ALT_ZONE %in% c('Commonwealth Island',
                                          'Commonwealth Island Zone'),]
GBRMPA2$ALT_ZONE <- factor(GBRMPA2$ALT_ZONE,
                           levels=c("Dark Blue Zone",
                                    "Green Zone",
                                    "Light Blue Zone",
                                    "Olive Green Zone",
                                    "Orange Zone",
                                    "Pink Zone",
                                    "Yellow Zone"),
                           labels=c("DB",'GR',"LB","OG","OR","PI","YL"))
GBRMPA_zoning2 <- c("#006BA4","#1A9850",
                    "#A6CEE3","#66A61E","#FF7F00","#F781BF",
                    "#FFD92F")

ParkZonesPlot <- ggplot() +
  geom_sf(data=GBRMPA2, aes(fill=ALT_ZONE), alpha=1) +
  scale_fill_manual(name="Park Zoning",
                    values=GBRMPA_zoning2,
                    guide='none') +
  geom_sf(data = AUS_coastline) +
  coord_sf(xlim = c(141, 155), ylim = c(-25, -10)) +
  scale_x_continuous(expand=c(0,0), 
                     breaks=c(142,144,146,148,150,152,154),
                     labels=c("142°E","","","148°E","","","154°E")) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.title=element_text(face="bold"),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.position=c(0.75, 0.72),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('c')

# Graticulde plots - Subplots D & E
# Inset plot data prep
# Graticules config - CCAM
# Define the extent for the graticules based on your specified longitudes and latitudes
xmin <- 138
xmax <- 155
ymin <- -28
ymax <- -10
spacing <- 0.1

# Create two sequences for longitudes and latitudes
long <- seq(xmin, xmax, by = spacing)
lat <- seq(ymin, ymax, by = spacing)

# Create horizontal lines (constant latitude)
h_lines <- st_sfc(lapply(lat, function(lat) st_linestring(matrix(c(xmin, lat, xmax, lat), ncol = 2, byrow = TRUE))))

# Create vertical lines (constant longitude)
v_lines <- st_sfc(lapply(long, function(long) st_linestring(matrix(c(long, ymin, long, ymax), ncol = 2, byrow = TRUE))))

# Combine horizontal and vertical lines
CCAM_graticules <- st_sf(geometry = st_union(h_lines, v_lines))

# Set crs to WGS 84 (latitude/longitude)
st_crs(CCAM_graticules) <- st_crs(4326)

# Graticule config - CMIP6
spacing <- 1

# Create two sequences for longitudes and latitudes
long <- seq(xmin, xmax, by = spacing)
lat <- seq(ymin, ymax, by = spacing)

# Create horizontal lines (constant latitude)
h_lines <- st_sfc(lapply(lat, function(lat) st_linestring(matrix(c(xmin, lat, xmax, lat), ncol = 2, byrow = TRUE))))

# Create vertical lines (constant longitude)
v_lines <- st_sfc(lapply(long, function(long) st_linestring(matrix(c(long, ymin, long, ymax), ncol = 2, byrow = TRUE))))

# Combine horizontal and vertical lines
CMIP6_graticules <- st_sf(geometry = st_union(h_lines, v_lines))

# Set crs to WGS 84 (latitude/longitude)
st_crs(CMIP6_graticules) <- st_crs(4326)

# Fill scale for GBRMPA zoning
GBRMPA_zoning <- c("#8a60b0","#6f63bb","#006BA4","#1A9850",
                   "#A6CEE3","#66A61E","#FF7F00","#F781BF",
                   "#FFD92F")

# Plots
CCAM_graticulesPlot <- ggplot() +
  geom_sf(data=GBRMPA, aes(fill=ALT_ZONE)) +
  geom_sf(data = CCAM_graticules, colour = "black", size = 0.3)+
  scale_fill_manual(values=GBRMPA_zoning,
                    guide="none") +
  geom_sf(data = AUS_coastline) +
  coord_sf(xlim = c(148.5, 149.5), ylim = c(-21, -19.8)) +
  scale_x_continuous(expand=c(0,0), 
                     breaks=c(148.6, 148.8, 149.0, 149.2, 149.4),
                     labels=c("148.6°E","","149°E","","149.4°E")) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('d')

CMIP6_graticulesPlot <- ggplot() +
  geom_sf(data=GBRMPA, aes(fill=ALT_ZONE)) +
  geom_sf(data = CMIP6_graticules, colour = "black", size = 0.3)+
  scale_fill_manual(values=GBRMPA_zoning,
                    guide="none") +
  geom_sf(data = AUS_coastline) +
  coord_sf(xlim = c(148.5, 149.5), ylim = c(-21, -19.8)) +
  scale_x_continuous(expand=c(0,0), 
                     breaks=c(148.6, 148.8, 149.0, 149.2, 149.4),
                     labels=c("148.6°E","","149°E","","149.4°E")) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.position = "bottom",
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('e')

# Combine Subplots B-E
CombinedSubplots <- plot_grid(ManagementAreasPlot, ParkZonesPlot,
                              CCAM_graticulesPlot, CMIP6_graticulesPlot,
                              nrow=2, ncol=2,
                              align="hv")

# Add inset to the main map
CCAMgridPlot <- plot_grid(CCAMgrid_MapPlot,
                          CombinedSubplots,
                          nrow=1,
                          axis="tb",
                          rel_widths = c(2,1)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))


ggsave(file=paste0(resultsDIR,"/Figures/Fig1_CCAMgrid.tif"),
       plot=CCAMgridPlot,
       height=200, width=450, units="mm", device="tiff", dpi=300, compression="lzw")

rm(CCAMgrid, CCAMgrid_reprojected, CCAMgrid_DF,
   earth_radius, conversion_factor, labels,
   CCAMgrid_MapPlot,
   xmin, xmax, ymin, ymax, spacing,
   long, lat, h_lines, v_lines,
   CCAM_graticules, CMIP6_graticules,
   GBRMPA_zoning, GBR_regions2, GBRMPA2,
   GBR_regions_centroids,
   ManagementAreasPlot, ParkZonesPlot,
   CCAM_graticulesPlot, CMIP6_graticulesPlot,
   CCAMgridPlot)

### Prep - Figure 2: Raw SST bias ####
# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf_SST)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf_SST)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf_SST)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...3) Observational data ####
CCI <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:6] <- paste0("Obs_", colnames(CCI)[4:6])

# ...4) Summarise data ####
tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
tosFULL$ModelID <- as.factor(tosFULL$ModelID)
tosFULL <- sqldf::sqldf("SELECT * from tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
tosFULL <- tosFULL[complete.cases(tosFULL),]

tosAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tosAGGR_Downscaler <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tos_geoAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                       Min=mean(Min),
                                       Max=mean(Max),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMin=mean(Obs_Min),
                                       ObsMax=mean(Obs_Max)),
                                    by=c("Longitude","Latitude","ModelID","Downscaler")]
tos_geoAGGR_Model$Diff_Mean <- tos_geoAGGR_Model$Mean - tos_geoAGGR_Model$ObsMean
tos_geoAGGR_Model$Diff_Min <- tos_geoAGGR_Model$Min - tos_geoAGGR_Model$ObsMin
tos_geoAGGR_Model$Diff_Max <- tos_geoAGGR_Model$Max - tos_geoAGGR_Model$ObsMax

tos_geoAGGR <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tos_geoAGGR$Diff_Mean <- tos_geoAGGR$Mean - tos_geoAGGR$ObsMean
tos_geoAGGR$Diff_Min <- tos_geoAGGR$Min - tos_geoAGGR$ObsMin
tos_geoAGGR$Diff_Max <- tos_geoAGGR$Max - tos_geoAGGR$ObsMax

gc()

# Extra stats
tos_ModelMeanBias <- tosFULL
tos_ModelMeanBias$Diff_Mean <- tos_ModelMeanBias$Mean - tos_ModelMeanBias$Obs_Mean
tos_ModelMeanBias$Model <- sapply(strsplit(as.character(tos_ModelMeanBias$ModelID), '[.]'),'[', 1)
tos_ModelMeanBias <- tos_ModelMeanBias[,.(Mean=mean(Diff_Mean),
                                          SD=sd(Diff_Mean)),
                                       by=c("Model","Downscaler")]

tos_DownscalerMeanBias <- tosFULL
tos_DownscalerMeanBias$Diff_Mean <- tos_DownscalerMeanBias$Mean - tos_DownscalerMeanBias$Obs_Mean
tos_DownscalerMeanBias <- tos_DownscalerMeanBias[,.(Mean=mean(Diff_Mean),
                                                    SD=sd(Diff_Mean)),
                                                 by=c("Downscaler")]

rm(tos_ModelMeanBias, tos_DownscalerMeanBias)

gc()


# ...5) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf_SST)
CCAM_CSIRO_tasFULL <- rbindlist(CCAM_CSIRO_tasFULL)
CCAM_UQ_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf_SST)
CCAM_UQ_tasFULL <- rbindlist(CCAM_UQ_tasFULL)

# ...6) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CMIP6/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf_SST)
CMIP6_tasFULL <- rbindlist(CMIP6_tasFULL)

# ...7) Observational data ####
BARRA <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:6] <- paste0("Obs_", colnames(BARRA)[4:6])

# ...8) Summarise data ####
tasFULL <- rbind(CCAM_CSIRO_tasFULL, CCAM_UQ_tasFULL, CMIP6_tasFULL)
tasFULL$ModelID <- as.factor(tasFULL$ModelID)
tasFULL <- sqldf::sqldf("SELECT * from tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
tasFULL <- tasFULL[complete.cases(tasFULL),]

tasAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tasAGGR_Downscaler <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tas_geoAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                       Min=mean(Min),
                                       Max=mean(Max),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMin=mean(Obs_Min),
                                       ObsMax=mean(Obs_Max)),
                                    by=c("Longitude","Latitude","ModelID","Downscaler")]
tas_geoAGGR_Model$Diff_Mean <- tas_geoAGGR_Model$Mean - tas_geoAGGR_Model$ObsMean
tas_geoAGGR_Model$Diff_Min <- tas_geoAGGR_Model$Min - tas_geoAGGR_Model$ObsMin
tas_geoAGGR_Model$Diff_Max <- tas_geoAGGR_Model$Max - tas_geoAGGR_Model$ObsMax

tas_geoAGGR <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tas_geoAGGR$Diff_Mean <- tas_geoAGGR$Mean - tas_geoAGGR$ObsMean
tas_geoAGGR$Diff_Min <- tas_geoAGGR$Min - tas_geoAGGR$ObsMin
tas_geoAGGR$Diff_Max <- tas_geoAGGR$Max - tas_geoAGGR$ObsMax

gc()

# Extra stats
tas_ModelMeanBias <- tasFULL
tas_ModelMeanBias$Diff_Mean <- tas_ModelMeanBias$Mean - tas_ModelMeanBias$Obs_Mean
tas_ModelMeanBias$Model <- sapply(strsplit(as.character(tas_ModelMeanBias$ModelID), '[.]'),'[', 1)
tas_ModelMeanBias <- tas_ModelMeanBias[,.(Mean=mean(Diff_Mean),
                                          SD=sd(Diff_Mean)),
                                       by=c("Model","Downscaler")]

tas_DownscalerMeanBias <- tasFULL
tas_DownscalerMeanBias$Diff_Mean <- tas_DownscalerMeanBias$Mean - tas_DownscalerMeanBias$Obs_Mean
tas_DownscalerMeanBias <- tas_DownscalerMeanBias[,.(Mean=mean(Diff_Mean),
                                                    SD=sd(Diff_Mean)),
                                                 by=c("Downscaler")]

rm(tas_ModelMeanBias, tas_DownscalerMeanBias)

gc()

### Figure 2 - Raw SST bias ####
# ...Plots
# ......Legend config - observations
# Define the labels for the x or y axis
Obs_labels <- seq(20, 32, 0.5)

# Define the lower bound and upper bound
Obs_lower_bound <- min(Obs_labels)
Obs_upper_bound <- max(Obs_labels)

# Create a logical vector indicating the positions of the lower bound, upper bound, and '0'
Obs_is_special_label <- Obs_labels == Obs_lower_bound | Obs_labels == Obs_upper_bound | Obs_labels %in% c(24.0, 28.0)

# Replace labels not at these positions with an empty string
Obs_labels[!Obs_is_special_label] <- ""
Obs_labels[1] <- paste0("< ", Obs_labels[1])
Obs_labels[length(Obs_labels)] <- paste0("> ", Obs_labels[length(Obs_labels)])

# ......Legend config - model bias
# # Define the labels for the x or y axis
mod_labels <- c(-1.4, '', -1.0, '', -0.6, '', '', 0,
                '', '', 0.6, '', 1.0, '', 1.4)

# ......tas
BARRAmean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=ObsMean-273.15)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Gold",
                              direction=1,
                              limits=c(20, 32),
                              n.breaks=15,
                              labels=Obs_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('a) BARRA-R2')

CMIP6_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('b) CMIP6')

CSIRO_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('c) ACS')

CCAMoc_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('d) QldFCP-2-OC')

CCAM_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('e) QldFCP-2')

# ......tos
CCImean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=ObsMean-273.15)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Gold",
                              direction=1,
                              limits=c(20, 32),
                              n.breaks=15,
                              labels=Obs_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('f) CCI')

CMIP6_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('g) CMIP6')

CSIRO_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('h) ACS')

CCAMoc_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('i) QldFCP-2-OC')

# Combined map
empty_plot <- ggplot() +
  theme_void() + # Removes all plot elements (axes, gridlines, etc.)
  theme(plot.background = element_rect(fill = "white", colour = NA))

ObsMap <- plot_grid(BARRAmean_mapPlot, CCImean_mapPlot,
                    nrow=2, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
tasModMap <- plot_grid(CMIP6_tasMean_mapPlot, CSIRO_tasMean_mapPlot, CCAMoc_tasMean_mapPlot, CCAM_tasMean_mapPlot,
                       ncol=4, nrow=1, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        # panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
tosModMap <- plot_grid(CMIP6_tosMean_mapPlot, CSIRO_tosMean_mapPlot, CCAMoc_tosMean_mapPlot, empty_plot,
                       ncol=4, nrow=1, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        # panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
ModMap <- plot_grid(tasModMap, tosModMap,
                    nrow=2, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))

# Add legends
Obs_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Gold",
                                      n = 14)
Obs_legend <- plot_discrete_cbar(breaks=c(-Inf,20,21,22,23,24,25,26,27,28,29,30,31,32,+Inf),
                                 labels=c("20","","","","24","","","","28","","","","32"),
                                 colors=Obs_palette,
                                 direction=-1,
                                 legend_title=expression(bold("Temperature (°C)")),
                                 legend_direction="horizontal",
                                 font_size=5)

Mod_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Blue-White Diverging",
                                      n = 32)
Mod_legend <- plot_discrete_cbar(breaks=c(-Inf,-1.5,-1.4,-1.3,-1.2,-1.1,-1.0,
                                          -0.9,-0.8,-0.7,-0.6,-0.5,-0.4,-0.3,-0.2,-0.1,0,
                                          0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0,
                                          1.1,1.2,1.3,1.4,1.5,+Inf),
                                 labels=c("","-1.4","","","","-1.0","","","","-0.6",
                                          "","","","","","0","","","","",
                                          "","0.6","","","","1.0","","","","1.4",
                                          ""),
                                 colors=Mod_palette,
                                 direction=-1,
                                 legend_title=expression(bold("Temperature bias (°C)")),
                                 legend_direction="horizontal",
                                 font_size=5)

# Combine legends
ObsMap2 <- plot_grid(ObsMap, Obs_legend,
                    ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))
ModMap2 <- plot_grid(ModMap, Mod_legend,
                     ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

SSTbiasMap <- plot_grid(ObsMap2, ModMap2,
                        ncol=2, rel_widths=c(1,4),
                        align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/Fig2_SSTbias.tif"),
       plot=SSTbiasMap,
       height=200, width=350, units="mm", device="tiff", dpi=300, compression="lzw")

### Supp Fig S1-S7 - Model specific SST bias ####
mod_labels <- c(-4, '', '', '', -2, '', '', '', 0,
                '', '', '', 2, '', '', '', 4)

ModSpec_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Blue-White Diverging",
                                          n = 18)
ModSpec_legend <- plot_discrete_cbar(breaks=c(-Inf,-4,-3.5,-3,-2.5,-2,-1.5,-1,-0.5,0,
                                              0.5,1,1.5,2,2.5,3,3.5,4,+Inf),
                                     labels=c("-4","","","","-2","","","",
                                              "0","","","","2","","","","4"),
                                     colors=ModSpec_palette,
                                     direction=-1,
                                     legend_title="Temperature bias (°C)",
                                     legend_direction="horizontal",
                                     font_size=5)
ModSpec_legend_padded <- plot_grid(NULL, ModSpec_legend, NULL,
                                   ncol = 3,
                                   rel_widths = c(1, 2, 1))

tasBias_CCAM <- ggplot() +
  geom_tile(data=tas_geoAGGR_Model[Downscaler=="CCAM10"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=6),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tasBias_CCAM <- plot_grid(tasBias_CCAM, ModSpec_legend_padded,
                     ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS1_tasBias_CCAM.tif"),
       plot=tasBias_CCAM,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tasBias_CCAMoc <- ggplot() +
  geom_tile(data=tas_geoAGGR_Model[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=6),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tasBias_CCAMoc <- plot_grid(tasBias_CCAMoc, ModSpec_legend_padded,
                          ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS2_tasBias_CCAMoc.tif"),
       plot=tasBias_CCAMoc,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tasBias_CSIRO <- ggplot() +
  geom_tile(data=tas_geoAGGR_Model[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=6),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tasBias_CSIRO <- plot_grid(tasBias_CSIRO, ModSpec_legend_padded,
                            ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS6_tasBias_CSIRO.tif"),
       plot=tasBias_CSIRO,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tasBias_CMIP6 <- ggplot() +
  geom_tile(data=tas_geoAGGR_Model[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=6),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=4),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tasBias_CMIP6 <- plot_grid(tasBias_CMIP6, ModSpec_legend_padded,
                           ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS4_tasBias_CMIP6.tif"),
       plot=tasBias_CMIP6,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tosBias_CCAMoc <- ggplot() +
  geom_tile(data=tos_geoAGGR_Model[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=6),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tosBias_CCAMoc <- plot_grid(tosBias_CCAMoc, ModSpec_legend_padded,
                           ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS3_tosBias_CCAMoc.tif"),
       plot=tosBias_CCAMoc,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tosBias_CSIRO <- ggplot() +
  geom_tile(data=tos_geoAGGR_Model[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=6),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tosBias_CSIRO <- plot_grid(tosBias_CSIRO, ModSpec_legend_padded,
                            ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS7_tosBias_CSIRO.tif"),
       plot=tosBias_CSIRO,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

tosBias_CMIP6 <- ggplot() +
  geom_tile(data=tos_geoAGGR_Model[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Temperature bias (" * degree * C * ")")),
                              palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-4, 4),
                              n.breaks=19,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(size=8),
        axis.text.y=element_text(size=8),
        strip.text=element_text(size=4),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "horizontal",
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  facet_wrap(~ModelID)

tosBias_CMIP6 <- plot_grid(tosBias_CMIP6, ModSpec_legend_padded,
                           ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS5_tosBias_CMIP6.tif"),
       plot=tosBias_CMIP6,
       height=200, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

### Prep - Figures 3-5: Raw SST model performance ####
rm(list = ls())
gc()
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/SST/Perkins_CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- LoadDataFull_Perkins(CCAM_CSIRO_tos)
CCAM_UQ_tosFULL <- LoadDataFull_Perkins(CCAM_UQ_tos)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/SST/Perkins_CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- LoadDataFull_Perkins(CMIP6_tos)

# ...3) Merge all dts and summarise data ####
CCAM_CSIRO_tosFULL <- as.data.frame(CCAM_CSIRO_tosFULL)
CCAM_CSIRO_tosFULL <- CCAM_CSIRO_tosFULL[,c("Latitude","Longitude",
                                            "Season","Model","Variant","Downscaler",
                                            "Perkins","Perkins-10",
                                            "Perkins-90")]
CCAM_UQ_tosFULL <- as.data.frame(CCAM_UQ_tosFULL)
CCAM_UQ_tosFULL <- CCAM_UQ_tosFULL[,c("Latitude","Longitude",
                                      "Season","Model","Variant","Downscaler",
                                      "Perkins","Perkins-10",
                                      "Perkins-90")]
CMIP6_tosFULL <- as.data.frame(CMIP6_tosFULL)
CMIP6_tosFULL <- CMIP6_tosFULL[,c("Latitude","Longitude",
                                  "Season","Model","Variant","Downscaler",
                                  "Perkins","Perkins-10",
                                  "Perkins-90")]

for (i in 7:9) {
  colnames(CCAM_CSIRO_tosFULL)[i] <- paste0('CCAM_', colnames(CCAM_CSIRO_tosFULL)[i])
  colnames(CCAM_UQ_tosFULL)[i] <- paste0('CCAM_', colnames(CCAM_UQ_tosFULL)[i])
  colnames(CMIP6_tosFULL)[i] <- paste0('CMIP6_', colnames(CMIP6_tosFULL)[i])
}

# Full summary - aggregate
CCAM_CSIRO_tosFULL <- setDT(CCAM_CSIRO_tosFULL)[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                                    `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`)),
                                                by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]
CCAM_UQ_tosFULL <- setDT(CCAM_UQ_tosFULL)[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                              `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`)),
                                          by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]
CMIP6_tosFULL <- setDT(CMIP6_tosFULL)[, .(CMIP6_Perkins=mean(CMIP6_Perkins),
                                          `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                                      by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]


tosDT_CSIRO_FULL <- as.data.table(sqldf::sqldf("SELECT * from CCAM_CSIRO_tosFULL LEFT JOIN
                             CMIP6_tosFULL USING (Latitude, Longitude, Season, Model, Variant)"))
tosDT_CSIRO_FULL <- tosDT_CSIRO_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                         `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`),
                                         CMIP6_Perkins=mean(CMIP6_Perkins),
                                         `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                                     by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]

tosDT_UQ_FULL <- as.data.table(sqldf::sqldf("SELECT * from CCAM_UQ_tosFULL LEFT JOIN
                             CMIP6_tosFULL USING (Latitude, Longitude, Season, Model, Variant)"))
tosDT_UQ_FULL <- tosDT_UQ_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                   `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`),
                                   CMIP6_Perkins=mean(CMIP6_Perkins),
                                   `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                               by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]

tosDT_FULL <- rbind(tosDT_UQ_FULL, tosDT_CSIRO_FULL)
tosDT_FULL$Downscaler <- factor(tosDT_FULL$Downscaler,
                                levels=c("CCAM10",
                                         "CCAM10oc",
                                         "CSIRO-CCAM10oc"),
                                labels=c("QldFCP-2",
                                         "QldFCP-2-OC",
                                         "ACS"))

rm(list = grep("CCAM|CMIP6|CSIRO|UQ", ls(), value = TRUE))

gc()

# ...4) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/SST/Perkins_CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- LoadDataFull_Perkins(CCAM_CSIRO_tas)
CCAM_UQ_tasFULL <- LoadDataFull_Perkins(CCAM_UQ_tas)

# ...5) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/SST/Perkins_CMIP6/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- LoadDataFull_Perkins(CMIP6_tas)

# ...6) Merge all dts and summarise data ####
# Full summary
CCAM_CSIRO_tasFULL <- as.data.frame(CCAM_CSIRO_tasFULL)
CCAM_CSIRO_tasFULL <- CCAM_CSIRO_tasFULL[,c("Latitude","Longitude",
                                            "Season","Model","Variant","Downscaler",
                                            "Perkins","Perkins-10",
                                            "Perkins-90")]
CCAM_UQ_tasFULL <- as.data.frame(CCAM_UQ_tasFULL)
CCAM_UQ_tasFULL <- CCAM_UQ_tasFULL[,c("Latitude","Longitude",
                                      "Season","Model","Variant","Downscaler",
                                      "Perkins","Perkins-10",
                                      "Perkins-90")]
CMIP6_tasFULL <- as.data.frame(CMIP6_tasFULL)
CMIP6_tasFULL <- CMIP6_tasFULL[,c("Latitude","Longitude",
                                  "Season","Model","Variant","Downscaler",
                                  "Perkins","Perkins-10",
                                  "Perkins-90")]

for (i in 7:9) {
  colnames(CCAM_CSIRO_tasFULL)[i] <- paste0('CCAM_', colnames(CCAM_CSIRO_tasFULL)[i])
  colnames(CCAM_UQ_tasFULL)[i] <- paste0('CCAM_', colnames(CCAM_UQ_tasFULL)[i])
  colnames(CMIP6_tasFULL)[i] <- paste0('CMIP6_', colnames(CMIP6_tasFULL)[i])
}

# Full summary - aggregate
CCAM_CSIRO_tasFULL <- setDT(CCAM_CSIRO_tasFULL)[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                                    `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`)),
                                                by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]
CCAM_UQ_tasFULL <- setDT(CCAM_UQ_tasFULL)[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                              `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`)),
                                          by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]
CMIP6_tasFULL <- setDT(CMIP6_tasFULL)[, .(CMIP6_Perkins=mean(CMIP6_Perkins),
                                          `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                                      by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]


tasDT_CSIRO_FULL <- as.data.table(sqldf::sqldf("SELECT * from CCAM_CSIRO_tasFULL LEFT JOIN
                             CMIP6_tasFULL USING (Latitude, Longitude, Season, Model, Variant)"))
tasDT_CSIRO_FULL <- tasDT_CSIRO_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                         `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`),
                                         CMIP6_Perkins=mean(CMIP6_Perkins),
                                         `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                                     by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]

tasDT_UQ_FULL <- as.data.table(sqldf::sqldf("SELECT * from CCAM_UQ_tasFULL LEFT JOIN
                             CMIP6_tasFULL USING (Latitude, Longitude, Season, Model, Variant)"))
tasDT_UQ_FULL <- tasDT_UQ_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                   `CCAM_Perkins-90`=mean(`CCAM_Perkins-90`),
                                   CMIP6_Perkins=mean(CMIP6_Perkins),
                                   `CMIP6_Perkins-90`=mean(`CMIP6_Perkins-90`)),
                               by=c("Latitude","Longitude","Season","Model","Variant","Downscaler")]

tasDT_FULL <- rbind(tasDT_UQ_FULL, tasDT_CSIRO_FULL)
tasDT_FULL$Downscaler <- factor(tasDT_FULL$Downscaler,
                                levels=c("CCAM10",
                                         "CCAM10oc",
                                         "CSIRO-CCAM10oc"),
                                labels=c("QldFCP-2",
                                         "QldFCP-2-OC",
                                         "ACS"))

rm(list = grep("CCAM|CMIP6|CSIRO|UQ", ls(), value = TRUE))

gc()

# ...7) Summary stats ####
tosDT_FULL$AbsDiff <- tosDT_FULL$CCAM_Perkins - tosDT_FULL$CMIP6_Perkins
tosDT_FULL$AbsDiff90 <- tosDT_FULL$`CCAM_Perkins-90` - tosDT_FULL$`CMIP6_Perkins-90`
tasDT_FULL$AbsDiff <- tasDT_FULL$CCAM_Perkins - tasDT_FULL$CMIP6_Perkins
tasDT_FULL$AbsDiff90 <- tasDT_FULL$`CCAM_Perkins-90` - tasDT_FULL$`CMIP6_Perkins-90`

# ...8) Ensemble and geographic summary ####
# Ensemble means
# tas
tasDT_ensmean <- tasDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                CMIP6_Perkins=mean(CMIP6_Perkins),
                                CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                AbsDiff=mean(AbsDiff),
                                AbsDiff90=mean(AbsDiff90)),
                            by=c("Downscaler","Season")]
tasDT_ensmean$Model <- "Ensemble"
tasDT_ensmean$Variant <- "Ensemble"
tasDT_ensmean$Season <- factor(tasDT_ensmean$Season,
                               levels=season_levels,
                               labels=season_labels)
tasDT_ensmean$ModelID <- factor(tasDT_ensmean$Downscaler,
                                levels=c("ACS",
                                         "QldFCP-2-OC",
                                         "QldFCP-2"),
                                labels=c("Ensemble Mean - ACS",
                                         "Ensemble Mean - QldFCP-2-OC",
                                         "Ensemble Mean - QldFCP-2"))
tasDT_ensmean <- tasDT_ensmean[,c("ModelID","Model","Variant","Downscaler","Season",
                                  "CCAM_Perkins","CMIP6_Perkins",
                                  "CCAM_Perkins90","CMIP6_Perkins90",
                                  "AbsDiff","AbsDiff90")]

# tos
tosDT_ensmean <- tosDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                CMIP6_Perkins=mean(CMIP6_Perkins),
                                CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                AbsDiff=mean(AbsDiff),
                                AbsDiff90=mean(AbsDiff90)),
                            by=c("Downscaler","Season")]
tosDT_ensmean$Model <- "Ensemble"
tosDT_ensmean$Variant <- "Ensemble"
tosDT_ensmean$Season <- factor(tosDT_ensmean$Season,
                               levels=season_levels,
                               labels=season_labels)
tosDT_ensmean$ModelID <- factor(tosDT_ensmean$Downscaler,
                                levels=c("ACS",
                                         "QldFCP-2-OC"),
                                labels=c("Ensemble Mean - ACS",
                                         "Ensemble Mean - QldFCP-2-OC"))
tosDT_ensmean <- tosDT_ensmean[,c("ModelID","Model","Variant","Downscaler","Season",
                                  "CCAM_Perkins","CMIP6_Perkins",
                                  "CCAM_Perkins90","CMIP6_Perkins90",
                                  "AbsDiff","AbsDiff90")]

# tas dataset summary
tasDT_FULLAGGR <- tasDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                 CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                 CMIP6_Perkins=mean(CMIP6_Perkins),
                                 CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                 AbsDiff=mean(AbsDiff),
                                 AbsDiff90=mean(AbsDiff90)),
                             by=c("Model","Variant","Downscaler","Season")]
tasDT_FULLAGGR$Season <- factor(tasDT_FULLAGGR$Season,
                                levels=season_levels,
                                labels=season_labels)
tasDT_FULLAGGR$ModelID <- factor(paste0(tasDT_FULLAGGR$Model,'.',
                                        tasDT_FULLAGGR$Variant,'.',
                                        tasDT_FULLAGGR$Downscaler),
                                 levels=tas_levels,
                                 labels=tas_labels)
tasDT_FULLAGGR <- tasDT_FULLAGGR[,c("ModelID","Model","Variant","Downscaler","Season",
                                    "CCAM_Perkins","CMIP6_Perkins",
                                    "CCAM_Perkins90","CMIP6_Perkins90",
                                    "AbsDiff","AbsDiff90")]
tasDT_FULLAGGR <- rbind(tasDT_FULLAGGR, tasDT_ensmean)
tasDT_FULLAGGR$ModelID <- factor(tasDT_FULLAGGR$ModelID,
                                 levels=tas_enslabels,
                                 labels=tas_enslabels)

# tos dataset summary
tosDT_FULLAGGR <- tosDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                 CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                 CMIP6_Perkins=mean(CMIP6_Perkins),
                                 CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                 AbsDiff=mean(AbsDiff),
                                 AbsDiff90=mean(AbsDiff90)),
                             by=c("Model","Variant","Downscaler","Season")]
tosDT_FULLAGGR$Season <- factor(tosDT_FULLAGGR$Season,
                                levels=season_levels,
                                labels=season_labels)
tosDT_FULLAGGR$ModelID <- factor(paste0(tosDT_FULLAGGR$Model,'.',
                                        tosDT_FULLAGGR$Variant,'.',
                                        tosDT_FULLAGGR$Downscaler),
                                 levels=tos_levels,
                                 labels=tos_labels)
tosDT_FULLAGGR <- tosDT_FULLAGGR[,c("ModelID","Model","Variant","Downscaler","Season",
                                    "CCAM_Perkins","CMIP6_Perkins",
                                    "CCAM_Perkins90","CMIP6_Perkins90",
                                    "AbsDiff","AbsDiff90")]
tosDT_FULLAGGR <- rbind(tosDT_FULLAGGR, tosDT_ensmean)
tosDT_FULLAGGR$ModelID <- factor(tosDT_FULLAGGR$ModelID,
                                 levels=tos_enslabels,
                                 labels=tos_enslabels)

# tas geographical summary
tasDT_geoensmean <- tasDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                   CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                   CMIP6_Perkins=mean(CMIP6_Perkins),
                                   CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                   AbsDiff=mean(AbsDiff),
                                   AbsDiff90=mean(AbsDiff90)),
                               by=c("Longitude","Latitude","Downscaler","Season")]
tasDT_geoensmean$Season <- factor(tasDT_geoensmean$Season,
                                  levels=season_levels,
                                  labels=season_labels)
tasDT_geoensmean$ModelID <- factor(tasDT_geoensmean$Downscaler,
                                   levels=c("QldFCP-2",
                                            "QldFCP-2-OC",
                                            "ACS"),
                                   labels=c("QldFCP-2",
                                            "QldFCP-2-OC",
                                            "ACS"))

# tos geographical summary
tosDT_geoensmean <- tosDT_FULL[, .(CCAM_Perkins=mean(CCAM_Perkins),
                                   CCAM_Perkins90=mean(`CCAM_Perkins-90`),
                                   CMIP6_Perkins=mean(CMIP6_Perkins),
                                   CMIP6_Perkins90=mean(`CMIP6_Perkins-90`),
                                   AbsDiff=mean(AbsDiff),
                                   AbsDiff90=mean(AbsDiff90)),
                               by=c("Longitude","Latitude","Downscaler","Season")]
tosDT_geoensmean$Season <- factor(tosDT_geoensmean$Season,
                                  levels=season_levels,
                                  labels=season_labels)
tosDT_geoensmean$ModelID <- factor(tosDT_geoensmean$Downscaler,
                                   levels=c("QldFCP-2-OC",
                                            "ACS"),
                                   labels=c("QldFCP-2-OC",
                                            "ACS"))

# Fix the discrepancy in spatial coverage among CMIP6 models - exclude grids only available in higher-res models like CMIP6 CNRM
tst <- tosDT_geoensmean

tst_coords <- tst[Downscaler=="CCAM10oc" & Season=="Annual"]
tst_coords <- tst_coords[AbsDiff < 0]
tst_coords <- tst_coords[,c("Longitude","Latitude")]

tst$coords <- paste0(tst$Longitude, "_", tst$Latitude)
tst_coords$coords <- paste0(tst_coords$Longitude, "_", tst_coords$Latitude)

tst <- tst[!tst$coords %in% tst_coords$coords]

tosDT_geoensmean <- tst

rm(tst, tst_coords)

### ...9) Subset data to annual and seasonal for figure readability ####
tasDT_FULLAGGRsubset <- droplevels(tasDT_FULLAGGR[Season %in% c("Annual","Spring","Summer","Autumn","Winter")])
tosDT_FULLAGGRsubset <- droplevels(tosDT_FULLAGGR[Season %in% c("Annual","Spring","Summer","Autumn","Winter")])

tasDT_FULLAGGRsubset2 <- droplevels(tasDT_FULLAGGR[Season %in% c("Annual","Spring","Summer","Autumn","Winter"), .(
  Perkins_DIFF = mean(CCAM_Perkins - CMIP6_Perkins),
  Perkins90_DIFF = mean(CCAM_Perkins90 - CMIP6_Perkins90),
  Perkins_PercentDIFF = mean(100 * ((CCAM_Perkins - CMIP6_Perkins)/CMIP6_Perkins)),
  Perkins90_PercentDIFF = mean(100 * ((CCAM_Perkins90 - CMIP6_Perkins90)/CMIP6_Perkins90))
), by=c("Season","Downscaler")])
tosDT_FULLAGGRsubset2 <- droplevels(tosDT_FULLAGGR[Season %in% c("Annual","Spring","Summer","Autumn","Winter"), .(
  Perkins_DIFF = mean(CCAM_Perkins - CMIP6_Perkins),
  Perkins90_DIFF = mean(CCAM_Perkins90 - CMIP6_Perkins90),
  Perkins_PercentDIFF = mean(100 * ((CCAM_Perkins - CMIP6_Perkins)/CMIP6_Perkins)),
  Perkins90_PercentDIFF = mean(100 * ((CCAM_Perkins90 - CMIP6_Perkins90)/CMIP6_Perkins90))
), by=c("Season","Downscaler")])
### ...10) Percent improvement calculation ####
# Prep data
tasDT_FULLAGGRsubset[, `:=` (
  Perkins_PercentDIFF = (100 * ((CCAM_Perkins - CMIP6_Perkins)/CMIP6_Perkins)),
  Perkins90_PercentDIFF = (100 * ((CCAM_Perkins90 - CMIP6_Perkins90)/CMIP6_Perkins90))
)]

tosDT_FULLAGGRsubset[, `:=` (
  Perkins_PercentDIFF = (100 * ((CCAM_Perkins - CMIP6_Perkins)/CMIP6_Perkins)),
  Perkins90_PercentDIFF = (100 * ((CCAM_Perkins90 - CMIP6_Perkins90)/CMIP6_Perkins90))
)]

### Figure 3 - CCAM Perkins for raw SST ####
# Replace every other label with an empty string
tas_perkins <- ggplot() +
  geom_tile(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("a) tas")

tas_perkins90 <- ggplot() +
  geom_tile(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins90), colour='black') +
  geom_text(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("b) tas - 90th Percentile")

tos_perkins <- ggplot() +
  geom_tile(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("c) tos")

tos_perkins90 <- ggplot() +
  geom_tile(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins90), colour='black') +
  geom_text(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("d) tos - 90th Percentile")

# Replace every other label with an empty string
labels <- seq(0,1,0.05)
labels[c(F, T)] <- ""

perkins_legend <- ggplot() +
  geom_tile(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 24 - 0.5, ymax = 26 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              labels=labels) +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        legend.title.position="top",
        legend.key.width=unit(2, "cm"),
        plot.margin = margin(0, 0, 0, 0))
perkins_legend <- g_legend(perkins_legend)

combined_perkins <- plot_grid(tas_perkins, tas_perkins90,
                              tos_perkins, tos_perkins90,
                              nrow=2, ncol=2,
                              rel_widths=c(1,0.63),
                              rel_heights=c(1,1))
combined_perkins <- grid.arrange(arrangeGrob(combined_perkins,
                                             left=textGrob("Model", 
                                                           gp=gpar(fontface="bold", fontsize=15), rot=90),
                                             bottom=textGrob("Season", 
                                                             gp=gpar(fontface="bold", fontsize=15))))

combined_perkins <- plot_grid(combined_perkins, perkins_legend,
                              ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave(file=paste0(resultsDIR,"/Figures/Fig3_SST_Perkins.tif"),
       plot=combined_perkins,
       height=500, width=350, units="mm", device="tiff", dpi=300, compression="lzw")

### Figure S8 - CCAM Perkins for raw SST - ALL MONTHS ####
# Replace every other label with an empty string
tas_perkins <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("a) tas")

tas_perkins90 <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins90), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("b) tas - 90th Percentile")

tos_perkins <- ggplot() +
  geom_tile(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("c) tos")

tos_perkins90 <- ggplot() +
  geom_tile(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins90), colour='black') +
  geom_text(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("d) tos - 90th Percentile")

# Replace every other label with an empty string
labels <- seq(0,1,0.05)
labels[c(F, T)] <- ""

perkins_legend <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=CCAM_Perkins), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 24 - 0.5, ymax = 26 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              labels=labels) +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        legend.title.position="top",
        legend.key.width=unit(2, "cm"),
        plot.margin = margin(0, 0, 0, 0))
perkins_legend <- g_legend(perkins_legend)

combined_perkins <- plot_grid(tas_perkins, tas_perkins90,
                              tos_perkins, tos_perkins90,
                              nrow=2, ncol=2,
                              rel_widths=c(1,0.8),
                              rel_heights=c(1,1))
combined_perkins <- grid.arrange(arrangeGrob(combined_perkins,
                                             left=textGrob("Model", 
                                                           gp=gpar(fontface="bold", fontsize=15), rot=90),
                                             bottom=textGrob("Season", 
                                                             gp=gpar(fontface="bold", fontsize=15))))

combined_perkins <- plot_grid(combined_perkins, perkins_legend,
                              ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave(file=paste0(resultsDIR,"/Figures/FigS8_SST_Perkins_allMonths.tif"),
       plot=combined_perkins,
       height=500, width=600, units="mm", device="tiff", dpi=300, compression="lzw")

rm(tas_perkins, tos_perkins, 
   tas_perkins90, tos_perkins90, 
   labels, 
   perkins_legend, combined_perkins)
gc()

### Figure 4 - CCAM benefit over host GCM ####
tas_heatmap <- ggplot() +
  geom_tile(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     fill=AbsDiff), colour='black') +
  geom_text(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     label=round(AbsDiff,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top") +
  ylab("Model") +
  ggtitle("a) tas")

tas_heatmap90 <- ggplot() +
  geom_tile(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     fill=AbsDiff90), colour='black') +
  geom_text(data=tasDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     label=round(AbsDiff90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top") +
  ylab("Model") +
  ggtitle("b) tas - 90th Percentile")

tos_heatmap <- ggplot() +
  geom_tile(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     fill=AbsDiff), colour='black') +
  geom_text(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     label=round(AbsDiff,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("c) tos")

tos_heatmap90 <- ggplot() +
  geom_tile(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     fill=AbsDiff90), colour='black') +
  geom_text(data=tosDT_FULLAGGRsubset, aes(x=Season, y=ModelID,
                                     label=round(AbsDiff90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 5 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("d) tos - 90th Percentile")

# Replace every other label with an empty string
labels <- seq(-0.4,0.4,0.2)
labels[c(F, T)] <- ""

Heatmap_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Green-Gold Diverging",
                                          n = 12)
Heatmap_legend <- plot_discrete_cbar(breaks=c(-Inf,-0.5,-0.4,-0.3,-0.2,-0.1,0,
                                              0.1,0.2,0.3,0.4,0.5,+Inf),
                                     labels=c("","-0.4","","","","0",
                                              "","","","0.4",""),
                                     colors=Heatmap_palette,
                                     direction=1,
                                     legend_title=expression(bold("Added value of CCAM over host GCMs")),
                                     legend_direction="horizontal",
                                     font_size=5)
Heatmap_legend_padded <- plot_grid(NULL, Heatmap_legend, NULL,
                                   ncol = 3,
                                   rel_widths = c(1, 2, 1))

combined_heatmap <- plot_grid(tas_heatmap, tas_heatmap90,
                              tos_heatmap, tos_heatmap90,
                              nrow=2, ncol=2,
                              rel_widths=c(1,0.63),
                              rel_heights=c(1,1))
combined_heatmap <- grid.arrange(arrangeGrob(combined_heatmap,
                                             left=textGrob("Model", 
                                                           gp=gpar(fontface="bold", fontsize=15), rot=90),
                                             bottom=textGrob("Season", 
                                                             gp=gpar(fontface="bold", fontsize=15))))

combined_heatmap <- plot_grid(combined_heatmap, Heatmap_legend_padded,
                              ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave(file=paste0(resultsDIR,"/Figures/Fig4_CCAM_benefits.tif"),
       plot=combined_heatmap,
       height=500, width=350, units="mm", device="tiff", dpi=300, compression="lzw")

### Figure S10 - CCAM benefit over host GCM - ALL MONTHS ####
tas_heatmap <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=AbsDiff), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(AbsDiff,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top") +
  ylab("Model") +
  ggtitle("a) tas")

tas_heatmap90 <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=AbsDiff90), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(AbsDiff90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 22 - 0.5, ymax = 24 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top") +
  ylab("Model") +
  ggtitle("b) tas - 90th Percentile")

tos_heatmap <- ggplot() +
  geom_tile(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=AbsDiff), colour='black') +
  geom_text(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(AbsDiff,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("c) tos")

tos_heatmap90 <- ggplot() +
  geom_tile(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           fill=AbsDiff90), colour='black') +
  geom_text(data=tosDT_FULLAGGR, aes(x=Season, y=ModelID,
                                           label=round(AbsDiff90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 13 + 0.5),
            fill = "transparent", color = "black", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Downscaling benefit over host-GCM")),
                              palette="ggthemes::Red-Green-Gold Diverging",
                              direction=1,
                              n.breaks=13,
                              limits=c(-0.5,0.5),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("d) tos - 90th Percentile")

# Replace every other label with an empty string
labels <- seq(-0.4,0.4,0.2)
labels[c(F, T)] <- ""

Heatmap_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Green-Gold Diverging",
                                          n = 12)
Heatmap_legend <- plot_discrete_cbar(breaks=c(-Inf,-0.5,-0.4,-0.3,-0.2,-0.1,0,
                                              0.1,0.2,0.3,0.4,0.5,+Inf),
                                     labels=c("","-0.4","","","","0",
                                              "","","","0.4",""),
                                     colors=Heatmap_palette,
                                     direction=1,
                                     legend_title=expression(bold("Added value of CCAM over host GCMs")),
                                     legend_direction="horizontal",
                                     font_size=5)
Heatmap_legend_padded <- plot_grid(NULL, Heatmap_legend, NULL,
                                   ncol = 3,
                                   rel_widths = c(1, 2, 1))

combined_heatmap <- plot_grid(tas_heatmap, tas_heatmap90,
                              tos_heatmap, tos_heatmap90,
                              nrow=2, ncol=2,
                              rel_widths=c(1,0.8),
                              rel_heights=c(1,1))
combined_heatmap <- grid.arrange(arrangeGrob(combined_heatmap,
                                             left=textGrob("Model", 
                                                           gp=gpar(fontface="bold", fontsize=15), rot=90),
                                             bottom=textGrob("Season", 
                                                             gp=gpar(fontface="bold", fontsize=15))))

combined_heatmap <- plot_grid(combined_heatmap, Heatmap_legend_padded,
                              ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave(file=paste0(resultsDIR,"/Figures/FigS10_CCAM_benefits_allMonths.tif"),
       plot=combined_heatmap,
       height=500, width=600, units="mm", device="tiff", dpi=300, compression="lzw")

rm(tas_heatmap, tos_heatmap, 
   tas_heatmap90, tos_heatmap90, 
   labels,
   heatmap_legend, combined_heatmap)
gc()

### Figure 5 - CCAM benefits map ####
# ...Plots
# ......Legend config
# Define the labels for the x or y axis
labels <- seq(-0.3, 0.3, 0.02)

# Define the lower bound and upper bound
lower_bound <- min(labels)
upper_bound <- max(labels)

# Create a logical vector indicating the positions of the lower bound, upper bound, and '0'
is_special_label <- labels == lower_bound | labels == upper_bound | labels == 0

# Replace labels not at these positions with an empty string
labels[!is_special_label] <- ""
labels[1] <- paste0("< ", labels[1])
labels[length(labels)] <- paste0("> ", labels[length(labels)])

# ......tas - full distribution
tas_CCAM_mapPlot <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('a) tas : QldFCP-2')

tas_CCAMoc_mapPlot <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2-OC"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('b) tas : QldFCP-2-OC')

tas_CSIRO_CCAMoc_mapPlot <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "ACS"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('c) tas : ACS')

### ......tos - full distribution
tos_CCAMoc_mapPlot <- ggplot() +
  geom_tile(data=tosDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2-OC"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('d) tos : QldFCP-2-OC')

tos_CSIRO_CCAMoc_mapPlot <- ggplot() +
  geom_tile(data=tosDT_geoensmean[Season == "Annual" &
                                    ModelID == "ACS"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('e) tos : ACS')

# ......tas - top-end distribution
tas_CCAM_mapPlot90 <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff90)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('f) tas 90 : QldFCP-2')

tas_CCAMoc_mapPlot90 <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2-OC"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff90)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('g) tas 90 : QldFCP-2-OC')

tas_CSIRO_CCAMoc_mapPlot90 <- ggplot() +
  geom_tile(data=tasDT_geoensmean[Season == "Annual" &
                                    ModelID == "ACS"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff90)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('h) tas 90 : ACS')

### ......tos - top-end distribution
tos_CCAMoc_mapPlot90 <- ggplot() +
  geom_tile(data=tosDT_geoensmean[Season == "Annual" &
                                    ModelID == "QldFCP-2-OC"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff90)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              labels=labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('i) tos 90 : QldFCP-2-OC')

tos_CSIRO_CCAMoc_mapPlot90 <- ggplot() +
  geom_tile(data=tosDT_geoensmean[Season == "Annual" &
                                    ModelID == "ACS"], 
            aes(x=Longitude, y = Latitude, fill=AbsDiff90)) +
  geom_sf(data = Reefs['NAME'],
          fill = 'transparent', color= 'black', linetype = 2) +
  geom_sf(data = land_mask) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=33,
                              limits=c(-0.3,0.3),
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(legend.title=element_blank(),
        legend.direction="vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_blank(),
        strip.background=element_rect(colour="black", size=1),
        legend.key.size = unit(0.5, 'cm'),
        legend.position=c(0.15, 0.18),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('j) tos 90 : ACS')

# Combined map
tasMap <- plot_grid(tas_CCAM_mapPlot, 
                    tas_CCAMoc_mapPlot,
                    tas_CSIRO_CCAMoc_mapPlot,
                    tas_CCAM_mapPlot90, 
                    tas_CCAMoc_mapPlot90,
                    tas_CSIRO_CCAMoc_mapPlot90,
                    ncol=3, nrow=2,
                    align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(1, 1, 1, 1), "lines"))
tosMap <- plot_grid(tos_CCAMoc_mapPlot,
                    tos_CSIRO_CCAMoc_mapPlot,
                    tos_CCAMoc_mapPlot90,
                    tos_CSIRO_CCAMoc_mapPlot90,
                    ncol=2, nrow=2,
                    align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(1, 1, 1, 1), "lines"))
combined_map <- plot_grid(tasMap, tosMap,
                          nrow=1, rel_widths=c(6,3.7),
                          align="v", axis="tb") +
  theme(plot.margin = unit(c(0,0,0,0), "lines"))

map_palette <- paletteer::paletteer_c(palette = "grDevices::Geyser",
                                          n = 32)
map_legend <- plot_discrete_cbar(breaks=c(-Inf,-0.3,-0.28,-0.26,-0.24,-0.22,-0.2,
                                          -0.18,-0.16,-0.14,-0.12,-0.1,
                                          -0.08,-0.06,-0.04,-0.02,0,
                                          0.02,0.04,0.06,0.08,0.1,
                                          0.12,0.14,0.16,0.18,0.2,
                                          0.22,0.24,0.26,0.28,0.3,+Inf),
                                 labels=c("-0.3","","","","","-0.2",
                                          "","","","","-0.1",
                                          "","","","","0",
                                          "","","","","0.1",
                                          "","","","","0.2",
                                          "","","","","0.3"),
                                 colors=map_palette,
                                 direction=-1,
                                 legend_title=expression(bold("Added value of CCAM over host GCMs")),
                                 legend_direction="horizontal",
                                 font_size=5,
                                 width=0.2)
map_legend_padded <- plot_grid(NULL, NULL, map_legend, NULL, NULL,
                                   ncol = 5,
                                   rel_widths = c(1, 1, 1, 1, 1))

benefits_map <- plot_grid(combined_map, map_legend,
                          ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/Fig5_CCAM_benefitMap.tif"),
       plot=benefits_map,
       height=255, width=500, units="mm", device="tiff", dpi=300, compression="lzw")

### Prep - Supp Fig S9 - CMIP6 Perkins ####
### tos
files <- list.files(paste0(dataDIR,"/SST/Perkins_CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- LoadDataFull_Perkins(CMIP6_tos)

# Full summary
CMIP6_tosFULL <- as.data.frame(CMIP6_tosFULL)
CMIP6_tosFULL <- CMIP6_tosFULL[,c("Latitude","Longitude",
                                  "Season","Model","Variant","Downscaler",
                                  "Perkins","Perkins-10",
                                  "Perkins-90")]

tosDT_CMIP6 <- setDT(CMIP6_tosFULL)[, .(Perkins=mean(Perkins),
                                 Perkins90=mean(`Perkins-90`)),
                             by=c("Model","Variant","Downscaler","Season")]
tosDT_CMIP6$Season <- factor(tosDT_CMIP6$Season,
                                levels=season_levels,
                                labels=season_labels)

tosDT_CMIP6 <- tosDT_CMIP6[,c("Model","Variant","Downscaler","Season",
                                    "Perkins","Perkins90")]

tosDT_CMIP6_ensmean <- setDT(CMIP6_tosFULL)[, .(Perkins=mean(Perkins),
                                Perkins90=mean(`Perkins-90`)),
                            by=c("Downscaler","Season")]
tosDT_CMIP6_ensmean$Model <- "Ensemble Mean - CMIP6"
tosDT_CMIP6_ensmean$Variant <- "Ensemble"
tosDT_CMIP6_ensmean$Season <- factor(tosDT_CMIP6_ensmean$Season,
                               levels=season_levels,
                               labels=season_labels)

tosDT_CMIP6_ensmean <- tosDT_CMIP6_ensmean[,c("Model","Variant","Downscaler","Season",
                                  "Perkins","Perkins90")]

tosDT_CMIP6_FULL <- rbind(tosDT_CMIP6, tosDT_CMIP6_ensmean)
tosDT_CMIP6_FULL$ModelID <- factor(paste0(tosDT_CMIP6_FULL$Model,'.',
                                          tosDT_CMIP6_FULL$Variant,'.',
                                          tosDT_CMIP6_FULL$Downscaler),
                                 levels=tos_cmip6levels,
                                 labels=tos_cmip6labels)

### tas
files <- list.files(paste0(dataDIR,"/SST/Perkins_CMIP6/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- LoadDataFull_Perkins(CMIP6_tas)

# Full summary
CMIP6_tasFULL <- as.data.frame(CMIP6_tasFULL)
CMIP6_tasFULL <- CMIP6_tasFULL[,c("Latitude","Longitude",
                                  "Season","Model","Variant","Downscaler",
                                  "Perkins","Perkins-10",
                                  "Perkins-90")]

tasDT_CMIP6 <- setDT(CMIP6_tasFULL)[, .(Perkins=mean(Perkins),
                                        Perkins90=mean(`Perkins-90`)),
                                    by=c("Model","Variant","Downscaler","Season")]
tasDT_CMIP6$Season <- factor(tasDT_CMIP6$Season,
                             levels=season_levels,
                             labels=season_labels)

tasDT_CMIP6 <- tasDT_CMIP6[,c("Model","Variant","Downscaler","Season",
                              "Perkins","Perkins90")]

tasDT_CMIP6_ensmean <- setDT(CMIP6_tasFULL)[, .(Perkins=mean(Perkins),
                                                Perkins90=mean(`Perkins-90`)),
                                            by=c("Downscaler","Season")]
tasDT_CMIP6_ensmean$Model <- "Ensemble Mean - CMIP6"
tasDT_CMIP6_ensmean$Variant <- "Ensemble"
tasDT_CMIP6_ensmean$Season <- factor(tasDT_CMIP6_ensmean$Season,
                                     levels=season_levels,
                                     labels=season_labels)

tasDT_CMIP6_ensmean <- tasDT_CMIP6_ensmean[,c("Model","Variant","Downscaler","Season",
                                              "Perkins","Perkins90")]

tasDT_CMIP6_FULL <- rbind(tasDT_CMIP6, tasDT_CMIP6_ensmean)
tasDT_CMIP6_FULL$ModelID <- factor(paste0(tasDT_CMIP6_FULL$Model,'.',
                                          tasDT_CMIP6_FULL$Variant,'.',
                                          tasDT_CMIP6_FULL$Downscaler),
                                   levels=tas_cmip6levels,
                                   labels=tas_cmip6labels)

### Supp Fig S9 - CMIP6 Perkins ####
tas_perkins <- ggplot() +
  geom_tile(data=tasDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     fill=Perkins), colour='black') +
  geom_text(data=tasDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     label=round(Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 17 - 0.5, ymax = 17 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("a) tas")

tas_perkins90 <- ggplot() +
  geom_tile(data=tasDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     fill=Perkins90), colour='black') +
  geom_text(data=tasDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     label=round(Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 17 - 0.5, ymax = 17 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("b) tas - 90th Percentile")

tos_perkins <- ggplot() +
  geom_tile(data=tosDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     fill=Perkins), colour='black') +
  geom_text(data=tosDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     label=round(Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 12 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("c) tos")

tos_perkins90 <- ggplot() +
  geom_tile(data=tosDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     fill=Perkins90), colour='black') +
  geom_text(data=tosDT_CMIP6_FULL, aes(x=Season, y=ModelID,
                                     label=round(Perkins90,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 12 - 0.5, ymax = 12 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              guide="none") +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text.y=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab("Model") +
  ggtitle("d) tos - 90th Percentile")

# Replace every other label with an empty string
labels <- seq(0,1,0.05)
labels[c(F, T)] <- ""

perkins_legend <- ggplot() +
  geom_tile(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                     fill=CCAM_Perkins), colour='black') +
  geom_text(data=tasDT_FULLAGGR, aes(x=Season, y=ModelID,
                                     label=round(CCAM_Perkins,2)), colour='black') +
  geom_rect(aes(xmin = 1 - 0.5, xmax = 17 + 0.5, ymin = 24 - 0.5, ymax = 26 + 0.5),
            fill = "transparent", color = "red", size = 1.5) +
  scale_fill_paletteer_binned(name=expression(bold("Perkin's Skill Score")),
                              palette="grDevices::Geyser",
                              direction=-1,
                              n.breaks=20,
                              limits=c(0,1),
                              labels=labels) +
  scale_x_discrete(expand=c(0,0)) +
  scale_y_discrete(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.text.x=element_text(angle = 90, vjust = 0.5, hjust=1),
        legend.title.position="top",
        legend.key.width=unit(2, "cm"),
        plot.margin = margin(0, 0, 0, 0))
perkins_legend <- g_legend(perkins_legend)

combined_perkins <- plot_grid(tas_perkins, tas_perkins90,
                              tos_perkins, tos_perkins90,
                              nrow=2, ncol=2,
                              rel_widths=c(1,0.8),
                              rel_heights=c(1,1))
combined_perkins <- grid.arrange(arrangeGrob(combined_perkins,
                                             left=textGrob("Model", 
                                                           gp=gpar(fontface="bold", fontsize=15), rot=90),
                                             bottom=textGrob("Season", 
                                                             gp=gpar(fontface="bold", fontsize=15))))

combined_perkins <- plot_grid(combined_perkins, perkins_legend,
                              ncol=1, rel_heights=c(1,0.08)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave(file=paste0(resultsDIR,"/Figures/FigS9_CMIP6_SST_Perkins.tif"),
       plot=combined_perkins,
       height=500, width=600, units="mm", device="tiff", dpi=300, compression="lzw")


### Prep - Figure 6 - DHW range comparison ####
rm(list = ls())
gc()
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...3) Observational data ####
CCI <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:7] <- paste0("Obs_", colnames(CCI)[4:7])

# ...4) Summarise data ####
tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
tosFULL$ModelID <- as.factor(tosFULL$ModelID)
tosFULL <- sqldf::sqldf("SELECT * from tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
tosAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                   Max=mean(Max),
                                   Counts_over_DHW4=mean(Counts_over_DHW4),
                                   Counts_over_DHW8=mean(Counts_over_DHW8),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMax=mean(Obs_Max),
                                   ObsDHW4=mean(Obs_Counts_over_DHW4),
                                   ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                by=c("Year","ModelID","Downscaler")]
tosAGGR_Downscaler <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                     by=c("Year","Downscaler")]

gc()

# ...5) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf)
CCAM_CSIRO_tasFULL <- rbindlist(CCAM_CSIRO_tasFULL)
CCAM_UQ_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf)
CCAM_UQ_tasFULL <- rbindlist(CCAM_UQ_tasFULL)

# ...6) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf)
CMIP6_tasFULL <- rbindlist(CMIP6_tasFULL)

# ...7) Observational data ####
BARRA <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:7] <- paste0("Obs_", colnames(BARRA)[4:7])

# ...8) Summarise data ####
tasFULL <- rbind(CCAM_CSIRO_tasFULL, CCAM_UQ_tasFULL, CMIP6_tasFULL)
tasFULL$ModelID <- as.factor(tasFULL$ModelID)
tasFULL <- sqldf::sqldf("SELECT * from tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
tasAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                   Max=mean(Max),
                                   Counts_over_DHW4=mean(Counts_over_DHW4),
                                   Counts_over_DHW8=mean(Counts_over_DHW8),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMax=mean(Obs_Max),
                                   ObsDHW4=mean(Obs_Counts_over_DHW4),
                                   ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                by=c("Year","ModelID","Downscaler")]
tasAGGR_Downscaler <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                     by=c("Year","Downscaler")]

gc()

# ...9) Ensemble and geographic summary ####
# Ensemble means
# tas
tasDT_ensmean <- tasFULL[, .(Mean=mean(Mean),
                             Max=mean(Max),
                             Counts_over_DHW4=mean(Counts_over_DHW4),
                             Counts_over_DHW8=mean(Counts_over_DHW8),
                             ObsMean=mean(Obs_Mean),
                             ObsMax=mean(Obs_Max),
                             ObsDHW4=mean(Obs_Counts_over_DHW4),
                             ObsDHW8=mean(Obs_Counts_over_DHW8)),
                            by=c("Longitude","Latitude","Downscaler", "Year")]
tasDT_ensmean$ModelID <- factor(tasDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc",
                                         "CCAM10"),
                                labels=c("Ensemble Mean - CMIP6",
                                         "Ensemble Mean - ACS",
                                         "Ensemble Mean - QldFCP-2-OC",
                                         "Ensemble Mean - QldFCP-2"))
tasDT_ensmean$Downscaler <- factor(tasDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc",
                                         "CCAM10"),
                                labels=c("CMIP6",
                                         "ACS",
                                         "QldFCP-2-OC",
                                         "QldFCP-2"))

# tos
tosDT_ensmean <- tosFULL[, .(Mean=mean(Mean),
                             Max=mean(Max),
                             Counts_over_DHW4=mean(Counts_over_DHW4),
                             Counts_over_DHW8=mean(Counts_over_DHW8),
                             ObsMean=mean(Obs_Mean),
                             ObsMax=mean(Obs_Max),
                             ObsDHW4=mean(Obs_Counts_over_DHW4),
                             ObsDHW8=mean(Obs_Counts_over_DHW8)),
                         by=c("Longitude","Latitude","Downscaler", "Year")]
tosDT_ensmean$ModelID <- factor(tosDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc"),
                                labels=c("Ensemble Mean - CMIP6",
                                         "Ensemble Mean - ACS",
                                         "Ensemble Mean - QldFCP-2-OC"))
tosDT_ensmean$Downscaler <- factor(tosDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc"),
                                labels=c("CMIP6",
                                         "ACS",
                                         "QldFCP-2-OC"))

# ...10) Geographic subset for Reefs ####
# tas
tasDT_geoSubset <- geo_subset2(data=tasDT_ensmean,
                               shp=GBRMPA)
tasDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                       MaxBias = Max - ObsMax,
                       DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                       DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

tasDT_geoensmean <- tasDT_geoSubset[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(ObsMean),
                                        ObsMax=mean(ObsMax),
                                        ObsDHW4=mean(ObsDHW4),
                                        ObsDHW8=mean(ObsDHW8),
                                        MeanBias=mean(MeanBias),
                                        MaxBias=mean(MaxBias),
                                        DHW4Bias=mean(DHW4Bias),
                                        DHW8Bias=mean(DHW8Bias)),
                                    by=c("Downscaler", "Year")]
tasDT_geoBias <- setDT(tasDT_geoSubset)[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(ObsMean),
                                        ObsMax=mean(ObsMax),
                                        ObsDHW4=mean(ObsDHW4),
                                        ObsDHW8=mean(ObsDHW8),
                                        MeanBias=mean(MeanBias),
                                        MaxBias=mean(MaxBias),
                                        DHW4Bias=mean(DHW4Bias),
                                        DHW8Bias=mean(DHW8Bias)),
                                    by=c("Longitude","Latitude","Downscaler")]
tasDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                     grp_max = mean(MaxBias),
                     grp_DHW4 = mean(DHW4Bias),
                     grp_DHW8 = mean(DHW8Bias)), by = Downscaler]

# tos
tosDT_geoSubset <- geo_subset2(data=tosDT_ensmean,
                               shp=GBRMPA)
tosDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                       MaxBias = Max - ObsMax,
                       DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                       DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

tosDT_geoensmean <- tosDT_geoSubset[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(ObsMean),
                                        ObsMax=mean(ObsMax),
                                        ObsDHW4=mean(ObsDHW4),
                                        ObsDHW8=mean(ObsDHW8),
                                        MeanBias=mean(MeanBias),
                                        MaxBias=mean(MaxBias),
                                        DHW4Bias=mean(DHW4Bias),
                                        DHW8Bias=mean(DHW8Bias)),
                                    by=c("Downscaler", "Year")]
tosDT_geoBias <- setDT(tosDT_geoSubset)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(ObsMean),
                                            ObsMax=mean(ObsMax),
                                            ObsDHW4=mean(ObsDHW4),
                                            ObsDHW8=mean(ObsDHW8),
                                            MeanBias=mean(MeanBias),
                                            MaxBias=mean(MaxBias),
                                            DHW4Bias=mean(DHW4Bias),
                                            DHW8Bias=mean(DHW8Bias)),
                                        by=c("Longitude","Latitude","Downscaler")]
tosDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                     grp_max = median(MaxBias),
                     grp_DHW4 = median(DHW4Bias),
                     grp_DHW8 = median(DHW8Bias)), by = Downscaler]

### Prep - Figures 6-7 - SST bias vs. DHW bias ####
rm(list = ls())
gc()
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf_SST)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf_SST)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf_SST)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...3) Observational data ####
CCI <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:6] <- paste0("Obs_", colnames(CCI)[4:6])

# ...4) Summarise data ####
tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
tosFULL$ModelID <- as.factor(tosFULL$ModelID)
tosFULL <- sqldf::sqldf("SELECT * from tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
tosAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tosAGGR_Downscaler <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tos_geoAGGR <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tos_geoAGGR$Diff_Mean <- tos_geoAGGR$Mean - tos_geoAGGR$ObsMean
tos_geoAGGR$Diff_Min <- tos_geoAGGR$Min - tos_geoAGGR$ObsMin
tos_geoAGGR$Diff_Max <- tos_geoAGGR$Max - tos_geoAGGR$ObsMax

gc()

# ...5) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf_SST)
CCAM_CSIRO_tasFULL <- rbindlist(CCAM_CSIRO_tasFULL)
CCAM_UQ_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf_SST)
CCAM_UQ_tasFULL <- rbindlist(CCAM_UQ_tasFULL)

# ...6) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummary/CMIP6"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf_SST)
CMIP6_tasFULL <- rbindlist(CMIP6_tasFULL)

# ...7) Observational data ####
BARRA <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:6] <- paste0("Obs_", colnames(BARRA)[4:6])

# ...8) Summarise data ####
tasFULL <- rbind(CCAM_CSIRO_tasFULL, CCAM_UQ_tasFULL, CMIP6_tasFULL)
tasFULL$ModelID <- as.factor(tasFULL$ModelID)
tasFULL <- sqldf::sqldf("SELECT * from tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
tasAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tasAGGR_Downscaler <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tas_geoAGGR <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tas_geoAGGR$Diff_Mean <- tas_geoAGGR$Mean - tas_geoAGGR$ObsMean
tas_geoAGGR$Diff_Min <- tas_geoAGGR$Min - tas_geoAGGR$ObsMin
tas_geoAGGR$Diff_Max <- tas_geoAGGR$Max - tas_geoAGGR$ObsMax

rm(list = grep("CCAM|CMIP6|CSIRO|UQ", ls(), value = TRUE))

gc()

# ...9) CCAM tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...10) CMIP6 tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...11) Observational DHW data ####
CCI <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:7] <- paste0("Obs_", colnames(CCI)[4:7])

# ...12) Summarise data ####
DHW_tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
DHW_tosFULL$ModelID <- as.factor(DHW_tosFULL$ModelID)
DHW_tosFULL <- sqldf::sqldf("SELECT * from DHW_tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
DHW_tosAGGR_Model <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                   Max=mean(Max),
                                   Counts_over_DHW4=mean(Counts_over_DHW4),
                                   Counts_over_DHW8=mean(Counts_over_DHW8),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMax=mean(Obs_Max),
                                   ObsDHW4=mean(Obs_Counts_over_DHW4),
                                   ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                by=c("Year","ModelID","Downscaler")]
DHW_tosAGGR_Downscaler <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                     by=c("Year","Downscaler")]
DHW_tos_geoAGGR <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                              by=c("Longitude","Latitude","Downscaler")]
DHW_tos_geoAGGR$Diff_Mean <- DHW_tos_geoAGGR$Mean - DHW_tos_geoAGGR$ObsMean
DHW_tos_geoAGGR$Diff_Min <- DHW_tos_geoAGGR$Min - DHW_tos_geoAGGR$ObsMin
DHW_tos_geoAGGR$Diff_Max <- DHW_tos_geoAGGR$Max - DHW_tos_geoAGGR$ObsMax

gc()

# ...13) CCAM tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_DHW_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf)
CCAM_CSIRO_DHW_tasFULL <- rbindlist(CCAM_CSIRO_DHW_tasFULL)
CCAM_UQ_DHW_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf)
CCAM_UQ_DHW_tasFULL <- rbindlist(CCAM_UQ_DHW_tasFULL)

# ...14) CMIP6 tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_DHW_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf)
CMIP6_DHW_tasFULL <- rbindlist(CMIP6_DHW_tasFULL)

# ...15) Observational DHW data ####
BARRA <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:7] <- paste0("Obs_", colnames(BARRA)[4:7])

# ...16) Summarise data ####
DHW_tasFULL <- rbind(CCAM_CSIRO_DHW_tasFULL, CCAM_UQ_DHW_tasFULL, CMIP6_DHW_tasFULL)
DHW_tasFULL$ModelID <- as.factor(DHW_tasFULL$ModelID)
DHW_tasFULL <- sqldf::sqldf("SELECT * from DHW_tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
DHW_tasAGGR_Model <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                   Max=mean(Max),
                                   Counts_over_DHW4=mean(Counts_over_DHW4),
                                   Counts_over_DHW8=mean(Counts_over_DHW8),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMax=mean(Obs_Max),
                                   ObsDHW4=mean(Obs_Counts_over_DHW4),
                                   ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                by=c("Year","ModelID","Downscaler")]
DHW_tasAGGR_Downscaler <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                     by=c("Year","Downscaler")]
DHW_tas_geoAGGR <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                      by=c("Longitude","Latitude","Downscaler")]
DHW_tas_geoAGGR$Diff_Mean <- DHW_tas_geoAGGR$Mean - DHW_tas_geoAGGR$ObsMean
DHW_tas_geoAGGR$Diff_Min <- DHW_tas_geoAGGR$Min - DHW_tas_geoAGGR$ObsMin
DHW_tas_geoAGGR$Diff_Max <- DHW_tas_geoAGGR$Max - DHW_tas_geoAGGR$ObsMax

gc()

# ...17) Ensemble and geographic summary ####
# Ensemble means
# tas
DHW_tasDT_ensmean <- DHW_tasFULL[, .(Mean=mean(Mean),
                             Max=mean(Max),
                             Counts_over_DHW4=mean(Counts_over_DHW4),
                             Counts_over_DHW8=mean(Counts_over_DHW8),
                             ObsMean=mean(Obs_Mean),
                             ObsMax=mean(Obs_Max),
                             ObsDHW4=mean(Obs_Counts_over_DHW4),
                             ObsDHW8=mean(Obs_Counts_over_DHW8)),
                         by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tasDT_ensmean$ModelID <- factor(DHW_tasDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc",
                                         "CCAM10"),
                                labels=c("CMIP6",
                                         "ACS",
                                         "QldFCP-2-OC",
                                         "QldFCP-2"))

# tos
DHW_tosDT_ensmean <- DHW_tosFULL[, .(Mean=mean(Mean),
                             Max=mean(Max),
                             Counts_over_DHW4=mean(Counts_over_DHW4),
                             Counts_over_DHW8=mean(Counts_over_DHW8),
                             ObsMean=mean(Obs_Mean),
                             ObsMax=mean(Obs_Max),
                             ObsDHW4=mean(Obs_Counts_over_DHW4),
                             ObsDHW8=mean(Obs_Counts_over_DHW8)),
                         by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tosDT_ensmean$ModelID <- factor(DHW_tosDT_ensmean$Downscaler,
                                levels=c("CMIP6",
                                         "CSIRO-CCAM10oc",
                                         "CCAM10oc"),
                                labels=c("CMIP6",
                                         "ACS",
                                         "QldFCP-2-OC"))

### ...18) Geographic subset for Reefs ####
# tas
DHW_tasDT_geoSubset <- geo_subset2(data=DHW_tasDT_ensmean,
                               shp=GBRMPA)
DHW_tasDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                       MaxBias = Max - ObsMax,
                       DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                       DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tasDT_geoensmean <- DHW_tasDT_geoSubset[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(ObsMean),
                                        ObsMax=mean(ObsMax),
                                        ObsDHW4=mean(ObsDHW4),
                                        ObsDHW8=mean(ObsDHW8),
                                        MeanBias=mean(MeanBias),
                                        MaxBias=mean(MaxBias),
                                        DHW4Bias=mean(DHW4Bias),
                                        DHW8Bias=mean(DHW8Bias)),
                                    by=c("Downscaler", "Year")]
DHW_tasDT_geoBias <- setDT(DHW_tasDT_geoSubset)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(ObsMean),
                                            ObsMax=mean(ObsMax),
                                            ObsDHW4=mean(ObsDHW4),
                                            ObsDHW8=mean(ObsDHW8),
                                            MeanBias=mean(MeanBias),
                                            MaxBias=mean(MaxBias),
                                            DHW4Bias=mean(DHW4Bias),
                                            DHW8Bias=mean(DHW8Bias)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHW_tasDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                     grp_max = mean(MaxBias),
                     grp_DHW4 = mean(DHW4Bias),
                     grp_DHW8 = mean(DHW8Bias)), by = Downscaler]

# tos
DHW_tosDT_geoSubset <- geo_subset2(data=DHW_tosDT_ensmean,
                               shp=GBRMPA)
DHW_tosDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                       MaxBias = Max - ObsMax,
                       DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                       DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tosDT_geoensmean <- DHW_tosDT_geoSubset[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(ObsMean),
                                        ObsMax=mean(ObsMax),
                                        ObsDHW4=mean(ObsDHW4),
                                        ObsDHW8=mean(ObsDHW8),
                                        MeanBias=mean(MeanBias),
                                        MaxBias=mean(MaxBias),
                                        DHW4Bias=mean(DHW4Bias),
                                        DHW8Bias=mean(DHW8Bias)),
                                    by=c("Downscaler", "Year")]
DHW_tosDT_geoBias <- setDT(DHW_tosDT_geoSubset)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(ObsMean),
                                            ObsMax=mean(ObsMax),
                                            ObsDHW4=mean(ObsDHW4),
                                            ObsDHW8=mean(ObsDHW8),
                                            MeanBias=mean(MeanBias),
                                            MaxBias=mean(MaxBias),
                                            DHW4Bias=mean(DHW4Bias),
                                            DHW8Bias=mean(DHW8Bias)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHW_tosDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                     grp_max = median(MaxBias),
                     grp_DHW4 = median(DHW4Bias),
                     grp_DHW8 = median(DHW8Bias)), by = Downscaler]

gc()
save.image(paste0(dataDIR,"/RData/BiasComparison.RData"))

rm(list=setdiff(ls(), c("tasFULL", "tosFULL", 
                        "DHW_tasFULL","DHW_tosFULL",
                        "GBRMPA")))
gc()

### ...19) Join data ####
# 1) tas
tas_pts <- st_as_sf(tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBRMPA))
tas_joined <- st_join(tas_pts, GBRMPA)

tasBias <- setDT(tasFULL)
tasBias[, GBRMPA := tas_joined$ALT_ZONE]

rm(tas_pts, tas_joined)
gc()

# 2) tos
tos_pts <- st_as_sf(tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBRMPA))
tos_joined <- st_join(tos_pts, GBRMPA)

tosBias <- setDT(tosFULL)
tosBias[, GBRMPA := tos_joined$ALT_ZONE]

rm(tos_pts, tos_joined)
gc()

# 3) tas - DHW
tas_pts <- st_as_sf(DHW_tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBRMPA))
tas_joined <- st_join(tas_pts, GBRMPA)

DHW_tasBias <- setDT(DHW_tasFULL)
DHW_tasBias[, GBRMPA := tas_joined$ALT_ZONE]

rm(tas_pts, tas_joined)
gc()

# 4) tos - DHW
tos_pts <- st_as_sf(DHW_tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBRMPA))
tos_joined <- st_join(tos_pts, GBRMPA)

DHW_tosBias <- setDT(DHW_tosFULL)
DHW_tosBias[, GBRMPA := tos_joined$ALT_ZONE]

rm(tos_pts, tos_joined)
gc()

### ...20) Supporting stats ####
# Data prep
DHW_tosBias <- DHW_tosBias[!is.na(GBRMPA)]
tosBias <- tosBias[!is.na(GBRMPA)]

# Subset tas data to GBRMPA
DHW_tasBias <- DHW_tasBias[!is.na(GBRMPA)]
tasBias <- tasBias[!is.na(GBRMPA)]

# Relevel factors
DHW_tasBias$Downscaler <- factor(DHW_tasBias$Downscaler,
                                 levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
tasBias$Downscaler <- factor(tasBias$Downscaler,
                                 levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
DHW_tosBias$Downscaler <- factor(DHW_tosBias$Downscaler,
                                 levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2-OC","ACS","CMIP6"))
tosBias$Downscaler <- factor(tosBias$Downscaler,
                                 levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2-OC","ACS","CMIP6"))

# Aggregate - Downscaler
DHWtas_Downscaler <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHWtos_Downscaler <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
tasBias_Downscaler <- setDT(tasBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]
tosBias_Downscaler <- setDT(tosBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]

tasComb_Downscaler <- DHWtas_Downscaler %>%
  left_join(tasBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tasComb_Downscaler <- tasComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Downscaler <- DHWtos_Downscaler %>%
  left_join(tosBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tosComb_Downscaler <- tosComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Downscaler_ensmean <- setDT(tasComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]
tosComb_Downscaler_ensmean <- setDT(tosComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]

# Aggregate - Model
DHWtas_Model <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","ModelID","Downscaler")]
DHWtos_Model <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","ModelID","Downscaler")]
tasBias_Model <- setDT(tasBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","ModelID","Downscaler")]
tosBias_Model <- setDT(tosBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","ModelID","Downscaler")]

tasComb_Model <- DHWtas_Model %>%
  left_join(tasBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tasComb_Model <- tasComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Model <- DHWtos_Model %>%
  left_join(tosBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tosComb_Model <- tosComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Model_ensmean <- setDT(tasComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]
tosComb_Model_ensmean <- setDT(tosComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]

# Aggregate - GBRMPA
DHWtas_GBRMPA <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","GBRMPA","Downscaler")]
DHWtos_GBRMPA <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","GBRMPA","Downscaler")]
tasBias_GBRMPA <- setDT(tasBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","GBRMPA","Downscaler")]
tosBias_GBRMPA <- setDT(tosBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","GBRMPA","Downscaler")]

tasComb_GBRMPA <- DHWtas_GBRMPA %>%
  left_join(tasBias_GBRMPA, by = c("Longitude", "Latitude", "GBRMPA","Downscaler"))
tasComb_GBRMPA <- setDT(tasComb_GBRMPA)[GBRMPA %in% c("Green Zone", "Dark Blue Zone", "Light Blue Zone")]
tasComb_GBRMPA$GBRMPA <- factor(tasComb_GBRMPA$GBRMPA,
                                levels=c("Green Zone", "Dark Blue Zone", "Light Blue Zone"),
                                labels=c("Green Zone", "Dark Blue Zone", "Light Blue Zone"))
tasComb_GBRMPA <- tasComb_GBRMPA[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_GBRMPA <- DHWtos_GBRMPA %>%
  left_join(tosBias_GBRMPA, by = c("Longitude", "Latitude", "GBRMPA","Downscaler"))
tosComb_GBRMPA <- setDT(tosComb_GBRMPA)[GBRMPA %in% c("Green Zone", "Dark Blue Zone", "Light Blue Zone")]
tosComb_GBRMPA$GBRMPA <- factor(tosComb_GBRMPA$GBRMPA,
                                levels=c("Green Zone", "Dark Blue Zone", "Light Blue Zone"),
                                labels=c("Green Zone", "Dark Blue Zone", "Light Blue Zone"))
tosComb_GBRMPA <- tosComb_GBRMPA[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_GBRMPA_ensmean <- setDT(tasComb_GBRMPA)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                    DHW_Max=mean(Max.x, na.rm=T),
                                                    DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                    DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                    SST_Mean=mean(Mean.y, na.rm=T),
                                                    SST_Min=mean(Min, na.rm=T),
                                                    SST_Max=mean(Max.y, na.rm=T),
                                                    SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                    SST_ObsMin=mean(ObsMin, na.rm=T),
                                                    SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                               by=c("GBRMPA","Downscaler")]
tosComb_GBRMPA_ensmean <- setDT(tosComb_GBRMPA)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                    DHW_Max=mean(Max.x, na.rm=T),
                                                    DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                    DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                    SST_Mean=mean(Mean.y, na.rm=T),
                                                    SST_Min=mean(Min, na.rm=T),
                                                    SST_Max=mean(Max.y, na.rm=T),
                                                    SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                    SST_ObsMin=mean(ObsMin, na.rm=T),
                                                    SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                               by=c("GBRMPA","Downscaler")]

### ...20.1) Variance ####
tasComb_stats <- tasComb_Model
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                          by=c("Downscaler")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(4,1,2,3)]
colnames(tasComb_variance) <- c("Variable","Model","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_Model
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(4,1,2,3)]
colnames(tosComb_variance) <- c("Variable","Model","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable ~ Model, value.var = "Value")

### ...20.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_Model
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(3,1,2)]
colnames(tasComb_dist) <- c("Variable","Model","Distance")


tosComb_dist <- tosComb_Model
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(3,1,2)]
colnames(tosComb_dist) <- c("Variable","Model","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable ~ Model, value.var = "Value")

### ...20.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/Table2_stats.csv"),
          row.names=F)

### ...20.4) GBR Marine Parks stats ####
### ...20.4.1) Variance ####
tasComb_stats <- tasComb_GBRMPA
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBRMPA")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(5,1:4)]
colnames(tasComb_variance) <- c("Variable","Model","Park zoning","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_GBRMPA
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBRMPA")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(5,1:4)]
colnames(tosComb_variance) <- c("Variable","Model","Park zoning","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model", "Park zoning"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable + `Park zoning` ~ Model, value.var = "Value")

### ...20.4.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_GBRMPA
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBRMPA")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(4,1:3)]
colnames(tasComb_dist) <- c("Variable","Model","Park zoning","Distance")

tosComb_dist <- tosComb_GBRMPA
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBRMPA")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(4,1:3)]
colnames(tosComb_dist) <- c("Variable","Model","Park zoning","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model", "Park zoning"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable + `Park zoning` ~ Model, value.var = "Value")

### ...20.4.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$`Park zoning` <- factor(StatsTable$`Park zoning`,
                                  levels=c("Green Zone",
                                           "Yellow Zone",
                                           "Dark Blue Zone",
                                           "Light Blue Zone"),
                                  labels=c("Green Zone",
                                           "Yellow Zone",
                                           "Dark Blue Zone",
                                           "Light Blue Zone"))
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable,`Park zoning`)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/TableS2_ParkZoning_stats.csv"),
          row.names=F)

### Figure 6 - SST bias vs. DHW bias ####
land_mask <- sf::st_read(paste0(dataDIR,"/GIS/ne_10m_land/ne_10m_land.shp"))
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))
tasPalette <- c("#D43F3A","#EEA236","#5CB85C","#357EBD")
tosPalette <- c("#EEA236","#5CB85C","#357EBD")

GBRMPA_inset <-ggplot() +
  geom_sf(data = GBR_regions_merged['Regional_u'],
          fill = 'transparent', color= 'red', linetype = 2) +
  geom_sf(data = land_mask) +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        plot.margin = margin(0, 0, 0, 0))

tasBiasPlot <- ggplot() +
  geom_point(data=tasComb_Downscaler, aes(y=(Mean.x-ObsMean.x), x=(Mean.y-ObsMean.y), color=Downscaler),
             alpha=0.3, size=0.4) +
  geom_point(data=tasComb_Downscaler_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), fill=Downscaler),
             size=4, shape=21, color='black') +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  scale_fill_manual(values=tasPalette,
                    guide="none") +
  scale_color_manual(values=tasPalette,
                     guide="none") +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean SST bias (" * degree * C * ")"))) +
  ggtitle("a) Near surface temperature (tas)")

tosBiasPlot <- ggplot() +
  geom_point(data=tosComb_Downscaler, aes(y=(Mean.x-ObsMean.x), x=(Mean.y-ObsMean.y), color=Downscaler),
             alpha=0.5, size=0.6) +
  geom_point(data=tosComb_Downscaler_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), fill=Downscaler),
             size=4, shape=21, color='black') +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  scale_fill_manual(values=tosPalette,
                    guide="none") +
  scale_color_manual(values=tosPalette,
                     guide="none") +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean SST bias (" * degree * C * ")"))) +
  ggtitle("b) Sea surface temperature (tos)")

Plotlegend <- ggplot() +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  geom_point(data=tasComb_Downscaler, aes(y=(Mean.x-ObsMean.x), x=(Mean.y-ObsMean.y), color=Downscaler),
             alpha=0.3, size=0.4) +
  geom_point(data=tasComb_Downscaler_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), fill=Downscaler),
             size=4, shape=21, color='black') +
  scale_fill_manual(values=tasPalette) +
  scale_color_manual(values=tasPalette) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title=element_blank(),
        legend.title.position="top",
        legend.key.width=unit(2, "cm")) +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean SST bias (" * degree * C * ")"))) +
  theme(legend.title.position="top",
        legend.key.width=unit(2, "cm"),
        plot.margin = margin(0, 0, 0, 0))
Plotlegend <- g_legend(Plotlegend)

BiasPlot <- plot_grid(tasBiasPlot, tosBiasPlot,
                      nrow=1, align='hv', axis='tblr')

BiasPlot <- ggdraw() +
  draw_plot(BiasPlot, 0, 0, 1, 1) +  # Add the combined plot
  draw_plot(GBRMPA_inset, -0.03, 0.1, 0.25, 0.25) +
  draw_label(expression(bold("Mean temperature bias (" * degree * C * ")")), x = 0.5, y = 0, vjust = 0, size = 14, fontface = "bold") +  # X-axis title
  draw_label(expression(bold("Mean DHW bias (" * degree * C * " / week)")), x = 0, y = 0.5, angle = 90, vjust = 1.5, size = 14, fontface = "bold")  # Y-axis title

BiasPlot <- plot_grid(BiasPlot, Plotlegend,
                      ncol=1, rel_heights=c(1,0.09)) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/Fig6_BiasPlot.tif"),
       plot=BiasPlot,
       height=150, width=300, units="mm", device="tiff", dpi=300, compression="lzw")

### Figure 7 - Bias in GBRMPA ####
GBRMPA_zoning <- c("#1A9850","#006BA4","#A6CEE3")
tas_shapes <- c(21,22,23,24)
tos_shapes <- c(22,23,24)

GBRMPA_zoning2 <- c("#8a60b0","#6f63bb","#006BA4","#1A9850",
                    "#A6CEE3","#66A61E","#FF7F00","#F781BF",
                    "#FFD92F")

GBRMPA_inset2 <- ggplot() +
  geom_sf(data=GBRMPA, aes(fill=ALT_ZONE), alpha=1) +
  scale_fill_manual(name="GBRMPA Zoning",
                    values=GBRMPA_zoning2,
                    guide="none") +
  geom_sf(data = land_mask) +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        plot.margin = margin(0, 0, 0, 0))

tasGBRplot <- ggplot() +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  geom_point(data=tasComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean),
                                              fill=GBRMPA, shape=Downscaler),
             size=5) +
  geom_point(data=tasComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                              color=GBRMPA, shape=Downscaler),
             size=5) +
  geom_point(data=tasComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                              shape=Downscaler),
             size=5) +
  scale_color_manual(name=expression(bold("Park Zone")),
                     values=GBRMPA_zoning) +
  scale_fill_manual(name=expression(bold("Park Zone")),
                    values=GBRMPA_zoning, 
                    guide="none") +
  scale_shape_manual(name=expression(bold("Model")),
                     values=tas_shapes) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.box="vertical",
        legend.direction = "vertical",
        legend.title.position="top",
        legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.5),
        legend.key.size = unit(0.2, "cm"),
        legend.spacing = unit(0, "cm"),
        legend.position=c(0.1, 0.27),
        legend.box.just = "left") +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean temperature bias (" * degree * C * ")"))) +
  ggtitle("c) NST : GBR Marine Park zones") +
  guides(color=guide_legend(order=2),
         shape=guide_legend(order=1))

tosGBRplot <- ggplot() +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  geom_point(data=tosComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean),
                                              fill=GBRMPA, shape=Downscaler),
             size=5) +
  geom_point(data=tosComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                              color=GBRMPA, shape=Downscaler),
             size=5) +
  geom_point(data=tosComb_GBRMPA_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                              shape=Downscaler),
             size=5) +
  scale_color_manual(name=expression(bold("Park Zone")),
                     values=GBRMPA_zoning, 
                     guide="none") +
  scale_fill_manual(name=expression(bold("Park Zone")),
                    values=GBRMPA_zoning, 
                    guide="none") +
  scale_shape_manual(name=expression(bold("Model")),
                     values=tos_shapes, 
                     guide="none") +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.5),
        legend.key.size = unit(1, "cm"),
        legend.spacing = unit(0, "cm"),
        legend.box.just = "left") +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean temperature bias (" * degree * C * ")"))) +
  ggtitle("d) SST : GBR Marine Park zones")

GBR_BiasPlot <- plot_grid(tasGBRplot, tosGBRplot,
                          nrow=1, align='hv', axis='tblr')

GBR_BiasPlot <- ggdraw() +
  draw_plot(GBR_BiasPlot, 0, 0, 1, 1) +  # Add the combined plot
  draw_plot(GBRMPA_inset2, 0.39, 0.12, 0.4, 0.4) +
  draw_label(expression(bold("Mean temperature bias (" * degree * C * ")")), x = 0.5, y = 0, vjust = 0, size = 14, fontface = "bold") +  # X-axis title
  draw_label(expression(bold("Mean DHW bias (" * degree * C * " / week)")), x = 0, y = 0.5, angle = 90, vjust = 1.5, size = 14, fontface = "bold")  # Y-axis title

### Prep - Figure 7.5 - GBR region bias plot ####
rm(list=setdiff(ls(), c("tasGBRplot","tosGBRplot",
                        "Plotlegend","GBR_BiasPlot",
                        "GBRMPA_inset","GBRMPA_inset2",
                        "GBR_regions")))

load(paste0(dataDIR,"/RData/BiasComparison.RData"))
rm(list=setdiff(ls(), c("tasFULL", "tosFULL", 
                        "DHW_tasFULL","DHW_tosFULL",
                        "tasGBRplot","tosGBRplot",
                        "Plotlegend","GBR_BiasPlot",
                        "GBR_regions")))

gc()

### 1)...Join data ####
# 1) tas
tas_pts <- st_as_sf(tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBR_regions))
tas_joined <- st_join(tas_pts, GBR_regions)

tasBias <- setDT(tasFULL)
tasBias[, GBR_regions := tas_joined$Regional_u]

rm(tas_pts, tas_joined)
gc()

# 2) tos
tos_pts <- st_as_sf(tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBR_regions))
tos_joined <- st_join(tos_pts, GBR_regions)

tosBias <- setDT(tosFULL)
tosBias[, GBR_regions := tos_joined$Regional_u]

rm(tos_pts, tos_joined)
gc()

# 3) tas - DHW
tas_pts <- st_as_sf(DHW_tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBR_regions))
tas_joined <- st_join(tas_pts, GBR_regions)

DHW_tasBias <- setDT(DHW_tasFULL)
DHW_tasBias[, GBR_regions := tas_joined$Regional_u]

rm(tas_pts, tas_joined)
gc()

# 4) tos - DHW
tos_pts <- st_as_sf(DHW_tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBR_regions))
tos_joined <- st_join(tos_pts, GBR_regions)

DHW_tosBias <- setDT(DHW_tosFULL)
DHW_tosBias[, GBR_regions := tos_joined$Regional_u]

rm(tos_pts, tos_joined)
gc()

source(paste0(workingDIR,"/CCAM_assessment_functions.R"))

DHW_tosBias <- DHW_tosBias[!is.na(GBR_regions)]
tosBias <- tosBias[!is.na(GBR_regions)]

# Subset tas data to GBRMPA
DHW_tasBias <- DHW_tasBias[!is.na(GBR_regions)]
tasBias <- tasBias[!is.na(GBR_regions)]

# Relevel factors
DHW_tasBias$Downscaler <- factor(DHW_tasBias$Downscaler,
                                 levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
tasBias$Downscaler <- factor(tasBias$Downscaler,
                             levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
DHW_tosBias$Downscaler <- factor(DHW_tosBias$Downscaler,
                                 levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2-OC","ACS","CMIP6"))
tosBias$Downscaler <- factor(tosBias$Downscaler,
                             levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2-OC","ACS","CMIP6"))

# Aggregate - Downscaler
DHWtas_Downscaler <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHWtos_Downscaler <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
tasBias_Downscaler <- setDT(tasBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]
tosBias_Downscaler <- setDT(tosBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]

tasComb_Downscaler <- DHWtas_Downscaler %>%
  left_join(tasBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tasComb_Downscaler <- tasComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Downscaler <- DHWtos_Downscaler %>%
  left_join(tosBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tosComb_Downscaler <- tosComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Downscaler_ensmean <- setDT(tasComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]
tosComb_Downscaler_ensmean <- setDT(tosComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]

# Aggregate - Model
DHWtas_Model <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
DHWtos_Model <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
tasBias_Model <- setDT(tasBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]
tosBias_Model <- setDT(tosBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]

tasComb_Model <- DHWtas_Model %>%
  left_join(tasBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tasComb_Model <- tasComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Model <- DHWtos_Model %>%
  left_join(tosBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tosComb_Model <- tosComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Model_ensmean <- setDT(tasComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]
tosComb_Model_ensmean <- setDT(tosComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]

# Aggregate - GBR regions
DHWtas_GBR <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","GBR_regions","Downscaler")]
DHWtos_GBR <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","GBR_regions","Downscaler")]
tasBias_GBR <- setDT(tasBias)[, .(Mean=mean(Mean),
                                  Min=mean(Min),
                                  Max=mean(Max),
                                  ObsMean=mean(Obs_Mean),
                                  ObsMin=mean(Obs_Min),
                                  ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","GBR_regions","Downscaler")]
tosBias_GBR <- setDT(tosBias)[, .(Mean=mean(Mean),
                                  Min=mean(Min),
                                  Max=mean(Max),
                                  ObsMean=mean(Obs_Mean),
                                  ObsMin=mean(Obs_Min),
                                  ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","GBR_regions","Downscaler")]

tasComb_GBR <- DHWtas_GBR %>%
  left_join(tasBias_GBR, by = c("Longitude", "Latitude", "GBR_regions","Downscaler"))
tasComb_GBR <- tasComb_GBR[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_GBR$GBR <- factor(tasComb_GBR$GBR,
                          levels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"),
                          labels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"))
tosComb_GBR <- DHWtos_GBR %>%
  left_join(tosBias_GBR, by = c("Longitude", "Latitude", "GBR_regions","Downscaler"))
tosComb_GBR <- tosComb_GBR[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_GBR$GBR <- factor(tosComb_GBR$GBR,
                          levels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"),
                          labels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"))

tasComb_GBR_ensmean <- setDT(tasComb_GBR)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                              DHW_Max=mean(Max.x, na.rm=T),
                                              DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                              DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                              SST_Mean=mean(Mean.y, na.rm=T),
                                              SST_Min=mean(Min, na.rm=T),
                                              SST_Max=mean(Max.y, na.rm=T),
                                              SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                              SST_ObsMin=mean(ObsMin, na.rm=T),
                                              SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                          by=c("GBR","Downscaler")]
tosComb_GBR_ensmean <- setDT(tosComb_GBR)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                              DHW_Max=mean(Max.x, na.rm=T),
                                              DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                              DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                              SST_Mean=mean(Mean.y, na.rm=T),
                                              SST_Min=mean(Min, na.rm=T),
                                              SST_Max=mean(Max.y, na.rm=T),
                                              SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                              SST_ObsMin=mean(ObsMin, na.rm=T),
                                              SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                          by=c("GBR","Downscaler")]

### ...2) Supporting stats ####
### ...2.1) GBR regions
### ...2.1.1) Variance ####
tasComb_stats <- tasComb_GBR
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBR_regions")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(5,1:4)]
colnames(tasComb_variance) <- c("Variable","Model","GBR region","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_GBR
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBR_regions")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(5,1:4)]
colnames(tosComb_variance) <- c("Variable","Model","GBR region","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model", "GBR region"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable + `GBR region` ~ Model, value.var = "Value")

### ...2.1.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_GBR
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBR_regions")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(4,1:3)]
colnames(tasComb_dist) <- c("Variable","Model","GBR region","Distance")


tosComb_dist <- tosComb_GBR
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBR_regions")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(4,1:3)]
colnames(tosComb_dist) <- c("Variable","Model","GBR region","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model", "GBR region"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable + `GBR region` ~ Model, value.var = "Value")

### ...2.1.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$`GBR region` <- factor(StatsTable$`GBR region`,
                                  levels=c("Far Northern Management Area",
                                           "Cairns/Cooktown Management Area",
                                           "Townsville/Whitsunday Management Area",
                                           "Mackay/Capricorn Management Area"),
                                  labels=c("Far Northern Management Area",
                                           "Cairns/Cooktown Management Area",
                                           "Townsville/Whitsunday Management Area",
                                           "Mackay/Capricorn Management Area"))
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable,`GBR region`)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/TableS1_GBRregion_stats.csv"),
          row.names=F)

### Figure 7.5 - Bias in GBR NRMs ####
source(paste0(workingDIR,"/plot_functions.R"))
GBR_NRMs <- c("#D43F3A","#EEA236","#5CB85C","#357EBD")
tas_shapes <- c(21,22,23,24)
tos_shapes <- c(22,23,24)

GBR_regions$Regional_u <- factor(GBR_regions$Regional_u,
                                 levels=c("Far Northern Management Area",
                                          "Cairns/Cooktown Management Area",
                                          "Townsville/Whitsunday Management Area",
                                          "Mackay/Capricorn Management Area"),
                                 labels=c("Far Northern Management Area",
                                          "Cairns/Cooktown Management Area",
                                          "Townsville/Whitsunday Management Area",
                                          "Mackay/Capricorn Management Area"))

GBRMPA_inset3 <- ggplot() +
  geom_sf(data = GBR_regions['Regional_u'],
          aes(fill=Regional_u),
          linetype = 2, linewidth = 1) +
  scale_fill_manual(name="GBR_regions",
                    values=GBR_NRMs,
                    guide="none") +
  geom_sf(data = land_mask) +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication() +
  theme(axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        plot.margin = margin(0, 0, 0, 0))

tasGBRplot <- ggplot() +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  geom_point(data=tasComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean),
                                           fill=GBR, shape=Downscaler),
             size=5) +
  geom_point(data=tasComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                           color=GBR, shape=Downscaler),
             size=5) +
  geom_point(data=tasComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                           shape=Downscaler),
             size=5) +
  scale_color_manual(name=expression(bold("Management area")),
                     values=GBR_NRMs) +
  scale_fill_manual(name=expression(bold("Management area")),
                    values=GBR_NRMs,
                    guide="none") +
  scale_shape_manual(name=expression(bold("Model")),
                     values=tas_shapes) +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.box="vertical",
        legend.direction = "vertical",
        legend.title.position="top",
        legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.5),
        legend.key.size = unit(0.2, "cm"),
        legend.spacing = unit(0, "cm"),
        legend.position=c(0.2, 0.3015),
        legend.box.just = "left") +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean temperature bias (" * degree * C * ")"))) +
  ggtitle("a) NST : GBR management areas") +
  guides(color=guide_legend(order=2),
         shape=guide_legend(order=1))

tosGBRplot <- ggplot() +
  geom_vline(xintercept=0, linetype=3) +
  geom_hline(yintercept=0, linetype=3) +
  geom_point(data=tosComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean),
                                           fill=GBR, shape=Downscaler),
             size=5) +
  geom_point(data=tosComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                           color=GBR, shape=Downscaler),
             size=5) +
  geom_point(data=tosComb_GBR_ensmean, aes(y=(DHW_Mean-DHW_ObsMean), x=(SST_Mean-SST_ObsMean), 
                                           shape=Downscaler),
             size=5) +
  scale_color_manual(name=expression(bold("Management area")),
                     values=GBR_NRMs, 
                     guide="none") +
  scale_fill_manual(name=expression(bold("Management area")),
                    values=GBR_NRMs, 
                    guide="none") +
  scale_shape_manual(name=expression(bold("Model")),
                     values=tos_shapes, 
                     guide="none") +
  theme_Publication() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title.position="top",
        legend.background = element_rect(colour = "black", fill = "white", linewidth = 0.5),
        legend.key.size = unit(1, "cm"),
        legend.spacing = unit(0, "cm"),
        legend.box.just = "left") +
  ylab(expression(bold("Mean DHW bias (" * degree * C * " / week)"))) +
  xlab(expression(bold("Mean temperature bias (" * degree * C * ")"))) +
  ggtitle("b) SST : GBR management areas ")

GBR_BiasPlot2 <- plot_grid(tasGBRplot, tosGBRplot,
                           nrow=1, align='hv', axis='tblr')

GBR_BiasPlot2 <- ggdraw() +
  draw_plot(GBR_BiasPlot2, 0, 0, 1, 1) +  # Add the combined plot
  draw_plot(GBRMPA_inset3, 0.39, 0.12, 0.4, 0.4) +
  draw_label(expression(bold("Mean temperature bias (" * degree * C * ")")), x = 0.5, y = 0, vjust = 0, size = 14, fontface = "bold") +  # X-axis title
  draw_label(expression(bold("Mean DHW bias (" * degree * C * " / week)")), x = 0, y = 0.5, angle = 90, vjust = 1.5, size = 14, fontface = "bold")  # Y-axis title

### Combined figure 7 ####
Comb_GBRbiasPlot <- plot_grid(GBR_BiasPlot2, GBR_BiasPlot,
                              nrow=2) + 
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/Fig7_GBRbiasPlot.tif"),
       plot=Comb_GBRbiasPlot,
       height=300, width=500, units="mm", device="tiff", dpi=300, compression="lzw")

### Prep - Figure 8 - Spatial benefits ####
source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

## Grid calculation done with Python script ##
grids_1deg <- fread(paste0(dataDIR,"/Data/output_table_nomask_1deg.csv"))
grids_01deg <- fread(paste0(dataDIR,"/Data/output_table_nomask_01deg.csv"))

grids_01deg$resolution <- "01deg"
grids_1deg$resolution <- "1deg"

grids <- rbind(grids_1deg, grids_01deg)

# Selected conservation important zones
grids_1deg_SelectZones <- fread(paste0(dataDIR,"/Data/output_table_nomask_1deg_selectZones.csv"))
grids_01deg_SelectZones <- fread(paste0(dataDIR,"/Data/output_table_nomask_01deg_selectZones.csv"))

grids_01deg_SelectZones$resolution <- "01deg"
grids_1deg_SelectZones$resolution <- "1deg"

grids_SelectZones <- rbind(grids_1deg_SelectZones, grids_01deg_SelectZones)

rm(grids_01deg_SelectZones, grids_1deg_SelectZones)

# Fill scale for GBRMPA zoning
GBRMPA_zoning <- c("#8a60b0","#6f63bb","#006BA4","#1A9850",
                   "#A6CEE3","#66A61E","#FF7F00","#F781BF",
                   "#FFD92F")

### Figure 8 - Spatial benefits ####
# ......Legend config
# Define the labels for the x or y axis
labels <- seq(0, 60, 1)

# Define the lower bound and upper bound
lower_bound <- min(labels)
upper_bound <- max(labels)

# Create a logical vector indicating the positions of the lower bound, upper bound, and '0'
is_special_label <- labels %in% c(0,30,60)

# Replace labels not at these positions with an empty string
labels[!is_special_label] <- ""
labels[length(labels)] <- paste0("> ", labels[length(labels)])

GBRMPA_plot <- ggplot() +
  geom_sf(data=GBRMPA, aes(fill=ALT_ZONE), alpha=1) +
  scale_fill_manual(name="Park zoning",
                    values=GBRMPA_zoning) +
  geom_sf(data = AUS_coastline) +
  coord_sf(xlim = c(141, 155), ylim = c(-25, -10)) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.title=element_text(face="bold"),
        legend.text = element_text(size = 12), # Adjust legend text size if necessary
        legend.direction = "vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.position=c(0.75, 0.72),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle("a) GBR Marine Park")

CCAM_gridPlot <- ggplot() +
  geom_tile(data=grids_01deg, aes(x=lon, y=lat, fill=number_of_polygons)) +
  geom_sf(data=GBRMPA, color="black", fill="transparent") +
  scale_fill_paletteer_binned(name=expression(bold("Number of MPA zones in a grid")),
                              palette="grDevices::Geyser",
                              direction=1,
                              limits=c(0,20),
                              n.breaks=20,
                              labels=c(0,'','','','','','','','','',10,
                                       '','','','','','','','','',20)) +
  geom_sf(data = AUS_coastline) +
  annotate("text", x = 151.75, y = -12.3, 
           label = "Number of MPA zones", 
           angle = 90, fontface='bold') +
  annotate("text", x = 152.15, y = -13.48, 
           label = "in a grid", 
           angle = 90, fontface='bold') +
  coord_sf(xlim = c(141, 155), ylim = c(-25, -10)) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.text = element_text(size = 12),
        legend.title = element_blank(),
        legend.direction = "vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        strip.background = element_rect(colour="white", fill="white"),
        legend.position=c(0.88,0.85),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('b) 0.1 degree grid')

CMIP6_gridPlot <-  ggplot() +
  geom_tile(data=grids_1deg, aes(x=lon, y=lat, fill=number_of_polygons)) +
  geom_sf(data=GBRMPA, color="black", fill="transparent") +
  scale_fill_paletteer_binned(name=expression(bold("Number of MPA zones in a grid")),
                              palette="grDevices::Geyser",
                              direction=1,
                              limits=c(0,20),
                              n.breaks=20,
                              labels=c(0,'','','','','','','','','',10,
                                       '','','','','','','','','',20)) +
  geom_sf(data = AUS_coastline) +
  annotate("text", x = 151.75, y = -12.3, 
           label = "Number of MPA zones", 
           angle = 90, fontface='bold') +
  annotate("text", x = 152.15, y = -13.48, 
           label = "in a grid", 
           angle = 90, fontface='bold') +
  coord_sf(xlim = c(141, 155), ylim = c(-25, -10)) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.text = element_text(size = 12),
        legend.title = element_blank(),
        legend.direction = "vertical",
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        strip.background = element_rect(colour="white", fill="white"),
        legend.position=c(0.88,0.85),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  ggtitle('c) 1 degree grid')

densityComparison <- ggplot() +
  geom_density(data=grids, aes(x=number_of_polygons, fill=resolution),
               adjust=3, alpha=0.5) +
  scale_fill_paletteer_d(palette="ggthemes::Tableau_10",
                         name="Model resolution",
                         breaks=c("01deg", "1deg"),
                         labels=c("0.1 degree", "1 degree")) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.title=element_text(face="bold"),
        legend.direction="vertical",
        legend.position=c(0.85, 0.7),
        strip.background = element_rect(colour="white", fill="white"),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  xlab("Number of park zones in a spatial grid") +
  ylab("Density") +
  ggtitle("d) All zones")

densityComparison_selectZones <- ggplot() +
  geom_density(data=grids_SelectZones, aes(x=number_of_polygons, fill=resolution),
               adjust=3, alpha=0.5) +
  scale_fill_paletteer_d(palette="ggthemes::Tableau_10",
                         name="Model resolution",
                         breaks=c("01deg", "1deg"),
                         labels=c("0.1 degree", "1 degree")) +
  scale_x_continuous(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication() +
  theme(legend.title=element_text(face="bold"),
        legend.direction="vertical",
        legend.position=c(0.85, 0.7),
        strip.background = element_rect(colour="white", fill="white"),
        plot.margin = unit(c(1,1,1,1), "lines")) +
  xlab("Number of park zones in a spatial grid") +
  ylab("Density") +
  ggtitle("e) Select zones - Green, Yellow, Orange, Pink")

gridPlots <- plot_grid(GBRMPA_plot, CCAM_gridPlot, CMIP6_gridPlot,
                       nrow=1, align="v", axis="tb") +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))
densityPlots <- plot_grid(densityComparison, densityComparison_selectZones,
                          nrow=1, align="v", axis="tb") +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

combined_plot <- plot_grid(gridPlots, densityPlots,
                           nrow=2, align="h", axis="lr",
                           rel_heights=c(1,0.4)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/Fig8_SpatialBenefits.tif"),
       plot=combined_plot,
       height=300, width=500, units="mm", device="tiff", dpi=300, compression="lzw")

### Extra analysis - CCAM vs CCAM BC ####
rm(list=ls())

gc()

source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

# A) GBRMPA stats ####
# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf_SST)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf_SST)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf_SST)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...3) Observational data ####
CCI <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:6] <- paste0("Obs_", colnames(CCI)[4:6])

# ...4) Summarise data ####
tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
tosFULL$ModelID <- as.factor(tosFULL$ModelID)
tosFULL <- sqldf::sqldf("SELECT * from tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
tosAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tosAGGR_Downscaler <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tos_geoAGGR <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tos_geoAGGR$Diff_Mean <- tos_geoAGGR$Mean - tos_geoAGGR$ObsMean
tos_geoAGGR$Diff_Min <- tos_geoAGGR$Min - tos_geoAGGR$ObsMin
tos_geoAGGR$Diff_Max <- tos_geoAGGR$Max - tos_geoAGGR$ObsMax

gc()

# ...5) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf_SST)
CCAM_CSIRO_tasFULL <- rbindlist(CCAM_CSIRO_tasFULL)
CCAM_UQ_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf_SST)
CCAM_UQ_tasFULL <- rbindlist(CCAM_UQ_tasFULL)

# ...6) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CMIP6"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf_SST)
CMIP6_tasFULL <- rbindlist(CMIP6_tasFULL)

# ...7) Observational data ####
BARRA <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:6] <- paste0("Obs_", colnames(BARRA)[4:6])

# ...8) Summarise data ####
tasFULL <- rbind(CCAM_CSIRO_tasFULL, CCAM_UQ_tasFULL, CMIP6_tasFULL)
tasFULL$ModelID <- as.factor(tasFULL$ModelID)
tasFULL <- sqldf::sqldf("SELECT * from tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
tasAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tasAGGR_Downscaler <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tas_geoAGGR <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tas_geoAGGR$Diff_Mean <- tas_geoAGGR$Mean - tas_geoAGGR$ObsMean
tas_geoAGGR$Diff_Min <- tas_geoAGGR$Min - tas_geoAGGR$ObsMin
tas_geoAGGR$Diff_Max <- tas_geoAGGR$Max - tas_geoAGGR$ObsMax

rm(list = grep("CCAM|CMIP6|CSIRO|UQ", ls(), value = TRUE))

gc()

### Figure S11 - SST BC bias ####
# ...Plots
# ......Legend config - observations
# Define the labels for the x or y axis
Obs_labels <- seq(20, 32, 0.5)

# Define the lower bound and upper bound
Obs_lower_bound <- min(Obs_labels)
Obs_upper_bound <- max(Obs_labels)

# Create a logical vector indicating the positions of the lower bound, upper bound, and '0'
Obs_is_special_label <- Obs_labels == Obs_lower_bound | Obs_labels == Obs_upper_bound | Obs_labels %in% c(24.0, 28.0)

# Replace labels not at these positions with an empty string
Obs_labels[!Obs_is_special_label] <- ""
Obs_labels[1] <- paste0("< ", Obs_labels[1])
Obs_labels[length(Obs_labels)] <- paste0("> ", Obs_labels[length(Obs_labels)])

# ......Legend config - model bias
# # Define the labels for the x or y axis
mod_labels <- c(-1.4, '', -1.0, '', -0.6, '', '', 0,
                '', '', 0.6, '', 1.0, '', 1.4)

# ......tas
BARRAmean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=ObsMean-273.15)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Gold",
                              direction=1,
                              limits=c(20, 32),
                              n.breaks=15,
                              labels=Obs_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('a) BARRA-R2')

CMIP6_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('b) CMIP6')

CSIRO_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('c) ACS')

CCAMoc_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('d) QldFCP-2-OC')

CCAM_tasMean_mapPlot <- ggplot() +
  geom_tile(data=tas_geoAGGR[Downscaler=="CCAM10"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.x=element_text(color='transparent'),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('e) QldFCP-2')

# ......tos
CCImean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=ObsMean-273.15)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Gold",
                              direction=1,
                              limits=c(20, 32),
                              n.breaks=15,
                              labels=Obs_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('f) CCI')

CMIP6_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CMIP6"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('g) CMIP6')

CSIRO_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CSIRO-CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('h) ACS')

CCAMoc_tosMean_mapPlot <- ggplot() +
  geom_tile(data=tos_geoAGGR[Downscaler=="CCAM10oc"], # Obs_* columns are BARRA data, so Downscaler choice is irrelevant
            aes(x=Longitude, y=Latitude, fill=Diff_Mean)) +
  geom_sf(data=Reefs["NAME"],
          fill="transparent", color="black", linetype=2) +
  geom_sf(data=land_mask) +
  scale_fill_paletteer_binned(palette="ggthemes::Red-Blue-White Diverging",
                              direction=-1,
                              limits=c(-1.5, 1.5),
                              n.breaks=33,
                              labels=mod_labels,
                              guide="none") +
  coord_sf(xlim = c(138, 155), ylim = c(-28, -10)) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_Publication_noMargin() +
  theme(axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        axis.text.y=element_text(color='transparent'),
        strip.background=element_rect(colour="black", size=1),
        plot.margin = unit(c(1, 1, 1, 1), "lines")) +
  ggtitle('i) QldFCP-2-OC')

# Combined map
empty_plot <- ggplot() +
  theme_void() + # Removes all plot elements (axes, gridlines, etc.)
  theme(plot.background = element_rect(fill = "white", colour = NA))

ObsMap <- plot_grid(BARRAmean_mapPlot, CCImean_mapPlot,
                    nrow=2, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
tasModMap <- plot_grid(CMIP6_tasMean_mapPlot, CSIRO_tasMean_mapPlot, CCAMoc_tasMean_mapPlot, CCAM_tasMean_mapPlot,
                       ncol=4, nrow=1, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        # panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
tosModMap <- plot_grid(CMIP6_tosMean_mapPlot, CSIRO_tosMean_mapPlot, CCAMoc_tosMean_mapPlot, empty_plot,
                       ncol=4, nrow=1, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        # panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))
ModMap <- plot_grid(tasModMap, tosModMap,
                    nrow=2, align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.margin = unit(c(0,0,0,0), "lines"))

# Add legends
Obs_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Gold",
                                      n = 14)
Obs_legend <- plot_discrete_cbar(breaks=c(-Inf,20,21,22,23,24,25,26,27,28,29,30,31,32,+Inf),
                                 labels=c("20","","","","24","","","","28","","","","32"),
                                 colors=Obs_palette,
                                 direction=-1,
                                 legend_title=expression(bold("Temperature (°C)")),
                                 legend_direction="horizontal",
                                 font_size=5)

Mod_palette <- paletteer::paletteer_c(palette = "ggthemes::Red-Blue-White Diverging",
                                      n = 32)
Mod_legend <- plot_discrete_cbar(breaks=c(-Inf,-1.5,-1.4,-1.3,-1.2,-1.1,-1.0,
                                          -0.9,-0.8,-0.7,-0.6,-0.5,-0.4,-0.3,-0.2,-0.1,0,
                                          0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,1.0,
                                          1.1,1.2,1.3,1.4,1.5,+Inf),
                                 labels=c("","-1.4","","","","-1.0","","","","-0.6",
                                          "","","","","","0","","","","",
                                          "","0.6","","","","1.0","","","","1.4",
                                          ""),
                                 colors=Mod_palette,
                                 direction=-1,
                                 legend_title=expression(bold("Temperature bias (°C)")),
                                 legend_direction="horizontal",
                                 font_size=5)

# Combine legends
ObsMap2 <- plot_grid(ObsMap, Obs_legend,
                     ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))
ModMap2 <- plot_grid(ModMap, Mod_legend,
                     ncol=1, rel_heights=c(1,0.2)) +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(0,0,0,0), "lines"))

SSTbiasMap <- plot_grid(ObsMap2, ModMap2,
                        ncol=2, rel_widths=c(1,4),
                        align='hv', axis='tblr') +
  theme(plot.background = element_rect(fill = "white", color = NA),
        plot.margin = unit(c(1,1,1,1), "lines"))

ggsave(file=paste0(resultsDIR,"/Figures/FigS11_SSTbias_BC.tif"),
       plot=SSTbiasMap,
       height=200, width=350, units="mm", device="tiff", dpi=300, compression="lzw")

# ...9) CCAM tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAMBC/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...10) CMIP6 tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6BC/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...11) Observational DHW data ####
CCI <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:7] <- paste0("Obs_", colnames(CCI)[4:7])

# ...12) Summarise data ####
DHW_tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
DHW_tosFULL$ModelID <- as.factor(DHW_tosFULL$ModelID)
DHW_tosFULL <- sqldf::sqldf("SELECT * from DHW_tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
DHW_tosAGGR_Model <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                           Max=mean(Max),
                                           Counts_over_DHW4=mean(Counts_over_DHW4),
                                           Counts_over_DHW8=mean(Counts_over_DHW8),
                                           ObsMean=mean(Obs_Mean),
                                           ObsMax=mean(Obs_Max),
                                           ObsDHW4=mean(Obs_Counts_over_DHW4),
                                           ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Year","ModelID","Downscaler")]
DHW_tosAGGR_Downscaler <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(Obs_Mean),
                                                ObsMax=mean(Obs_Max),
                                                ObsDHW4=mean(Obs_Counts_over_DHW4),
                                                ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                             by=c("Year","Downscaler")]
DHW_tos_geoAGGR <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                      by=c("Longitude","Latitude","Downscaler")]
DHW_tos_geoAGGR$Diff_Mean <- DHW_tos_geoAGGR$Mean - DHW_tos_geoAGGR$ObsMean
DHW_tos_geoAGGR$Diff_Min <- DHW_tos_geoAGGR$Min - DHW_tos_geoAGGR$ObsMin
DHW_tos_geoAGGR$Diff_Max <- DHW_tos_geoAGGR$Max - DHW_tos_geoAGGR$ObsMax

gc()

# ...13) CCAM tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAMBC/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_DHW_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf)
CCAM_CSIRO_DHW_tasFULL <- rbindlist(CCAM_CSIRO_DHW_tasFULL)
CCAM_UQ_DHW_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf)
CCAM_UQ_DHW_tasFULL <- rbindlist(CCAM_UQ_DHW_tasFULL)

# ...14) CMIP6 tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6BC/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_DHW_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf)
CMIP6_DHW_tasFULL <- rbindlist(CMIP6_DHW_tasFULL)

# ...15) Observational DHW data ####
BARRA <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:7] <- paste0("Obs_", colnames(BARRA)[4:7])

# ...16) Summarise data ####
DHW_tasFULL <- rbind(CCAM_CSIRO_DHW_tasFULL, CCAM_UQ_DHW_tasFULL, CMIP6_DHW_tasFULL)
DHW_tasFULL$ModelID <- as.factor(DHW_tasFULL$ModelID)
DHW_tasFULL <- sqldf::sqldf("SELECT * from DHW_tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
DHW_tasAGGR_Model <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                           Max=mean(Max),
                                           Counts_over_DHW4=mean(Counts_over_DHW4),
                                           Counts_over_DHW8=mean(Counts_over_DHW8),
                                           ObsMean=mean(Obs_Mean),
                                           ObsMax=mean(Obs_Max),
                                           ObsDHW4=mean(Obs_Counts_over_DHW4),
                                           ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Year","ModelID","Downscaler")]
DHW_tasAGGR_Downscaler <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(Obs_Mean),
                                                ObsMax=mean(Obs_Max),
                                                ObsDHW4=mean(Obs_Counts_over_DHW4),
                                                ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                             by=c("Year","Downscaler")]
DHW_tas_geoAGGR <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                      by=c("Longitude","Latitude","Downscaler")]
DHW_tas_geoAGGR$Diff_Mean <- DHW_tas_geoAGGR$Mean - DHW_tas_geoAGGR$ObsMean
DHW_tas_geoAGGR$Diff_Min <- DHW_tas_geoAGGR$Min - DHW_tas_geoAGGR$ObsMin
DHW_tas_geoAGGR$Diff_Max <- DHW_tas_geoAGGR$Max - DHW_tas_geoAGGR$ObsMax

gc()

# ...17) Ensemble and geographic summary ####
# Ensemble means
# tas
DHW_tasDT_ensmean <- DHW_tasFULL[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tasDT_ensmean$ModelID <- factor(DHW_tasDT_ensmean$Downscaler,
                                    levels=c("CMIP6",
                                             "CSIRO-CCAM10oc",
                                             "CCAM10oc",
                                             "CCAM10"),
                                    labels=c("CMIP6",
                                             "ACS",
                                             "QldFCP-2-OC",
                                             "QldFCP-2"))

# tos
DHW_tosDT_ensmean <- DHW_tosFULL[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tosDT_ensmean$ModelID <- factor(DHW_tosDT_ensmean$Downscaler,
                                    levels=c("CMIP6",
                                             "CSIRO-CCAM10oc",
                                             "CCAM10oc"),
                                    labels=c("CMIP6",
                                             "ACS",
                                             "QldFCP-2-OC"))

### ...18) Geographic subset for Reefs ####
# tas
DHW_tasDT_geoSubset <- geo_subset2(data=DHW_tasDT_ensmean,
                                   shp=GBRMPA)
DHW_tasDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                           MaxBias = Max - ObsMax,
                           DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                           DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tasDT_geoensmean <- DHW_tasDT_geoSubset[, .(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(ObsMean),
                                                ObsMax=mean(ObsMax),
                                                ObsDHW4=mean(ObsDHW4),
                                                ObsDHW8=mean(ObsDHW8),
                                                MeanBias=mean(MeanBias),
                                                MaxBias=mean(MaxBias),
                                                DHW4Bias=mean(DHW4Bias),
                                                DHW8Bias=mean(DHW8Bias)),
                                            by=c("Downscaler", "Year")]
DHW_tasDT_geoBias <- setDT(DHW_tasDT_geoSubset)[, .(Mean=mean(Mean),
                                                    Max=mean(Max),
                                                    Counts_over_DHW4=mean(Counts_over_DHW4),
                                                    Counts_over_DHW8=mean(Counts_over_DHW8),
                                                    ObsMean=mean(ObsMean),
                                                    ObsMax=mean(ObsMax),
                                                    ObsDHW4=mean(ObsDHW4),
                                                    ObsDHW8=mean(ObsDHW8),
                                                    MeanBias=mean(MeanBias),
                                                    MaxBias=mean(MaxBias),
                                                    DHW4Bias=mean(DHW4Bias),
                                                    DHW8Bias=mean(DHW8Bias)),
                                                by=c("Longitude","Latitude","Downscaler")]
DHW_tasDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                         grp_max = mean(MaxBias),
                         grp_DHW4 = mean(DHW4Bias),
                         grp_DHW8 = mean(DHW8Bias)), by = Downscaler]

# tos
DHW_tosDT_geoSubset <- geo_subset2(data=DHW_tosDT_ensmean,
                                   shp=GBRMPA)
DHW_tosDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                           MaxBias = Max - ObsMax,
                           DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                           DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tosDT_geoensmean <- DHW_tosDT_geoSubset[, .(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(ObsMean),
                                                ObsMax=mean(ObsMax),
                                                ObsDHW4=mean(ObsDHW4),
                                                ObsDHW8=mean(ObsDHW8),
                                                MeanBias=mean(MeanBias),
                                                MaxBias=mean(MaxBias),
                                                DHW4Bias=mean(DHW4Bias),
                                                DHW8Bias=mean(DHW8Bias)),
                                            by=c("Downscaler", "Year")]
DHW_tosDT_geoBias <- setDT(DHW_tosDT_geoSubset)[, .(Mean=mean(Mean),
                                                    Max=mean(Max),
                                                    Counts_over_DHW4=mean(Counts_over_DHW4),
                                                    Counts_over_DHW8=mean(Counts_over_DHW8),
                                                    ObsMean=mean(ObsMean),
                                                    ObsMax=mean(ObsMax),
                                                    ObsDHW4=mean(ObsDHW4),
                                                    ObsDHW8=mean(ObsDHW8),
                                                    MeanBias=mean(MeanBias),
                                                    MaxBias=mean(MaxBias),
                                                    DHW4Bias=mean(DHW4Bias),
                                                    DHW8Bias=mean(DHW8Bias)),
                                                by=c("Longitude","Latitude","Downscaler")]
DHW_tosDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                         grp_max = median(MaxBias),
                         grp_DHW4 = median(DHW4Bias),
                         grp_DHW8 = median(DHW8Bias)), by = Downscaler]

gc()

load(paste0(dataDIR,"/RData/BiasComparison.RData"))
rm(list=setdiff(ls(), c("tasFULL", "tosFULL", 
                        "DHW_tasFULL","DHW_tosFULL",
                        "GBRMPA")))

gc()

### ...19) Join data ####
# 1) tas
tas_pts <- st_as_sf(tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBRMPA))
tas_joined <- st_join(tas_pts, GBRMPA)

tasBias <- setDT(tasFULL)
tasBias[, GBRMPA := tas_joined$ALT_ZONE]

rm(tas_pts, tas_joined)
gc()

# 2) tos
tos_pts <- st_as_sf(tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBRMPA))
tos_joined <- st_join(tos_pts, GBRMPA)

tosBias <- setDT(tosFULL)
tosBias[, GBRMPA := tos_joined$ALT_ZONE]

rm(tos_pts, tos_joined)
gc()

# 3) tas - DHW
tas_pts <- st_as_sf(DHW_tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBRMPA))
tas_joined <- st_join(tas_pts, GBRMPA)

DHW_tasBias <- setDT(DHW_tasFULL)
DHW_tasBias[, GBRMPA := tas_joined$ALT_ZONE]

rm(tas_pts, tas_joined)
gc()

# 4) tos - DHW
tos_pts <- st_as_sf(DHW_tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBRMPA))
tos_joined <- st_join(tos_pts, GBRMPA)

DHW_tosBias <- setDT(DHW_tosFULL)
DHW_tosBias[, GBRMPA := tos_joined$ALT_ZONE]

rm(tos_pts, tos_joined)
gc()

DHW_tosBias <- DHW_tosBias[!is.na(GBRMPA)]
tosBias <- tosBias[!is.na(GBRMPA)]

# Subset tas data to GBRMPA
DHW_tasBias <- DHW_tasBias[!is.na(GBRMPA)]
tasBias <- tasBias[!is.na(GBRMPA)]

# Relevel factors
DHW_tasBias$Downscaler <- factor(DHW_tasBias$Downscaler,
                                 levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
tasBias$Downscaler <- factor(tasBias$Downscaler,
                             levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
DHW_tosBias$Downscaler <- factor(DHW_tosBias$Downscaler,
                                 levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2-OC","ACS","CMIP6"))
tosBias$Downscaler <- factor(tosBias$Downscaler,
                             levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2-OC","ACS","CMIP6"))

# Aggregate - Downscaler
DHWtas_Downscaler <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHWtos_Downscaler <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
tasBias_Downscaler <- setDT(tasBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]
tosBias_Downscaler <- setDT(tosBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]

tasComb_Downscaler <- DHWtas_Downscaler %>%
  left_join(tasBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tasComb_Downscaler <- tasComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Downscaler <- DHWtos_Downscaler %>%
  left_join(tosBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tosComb_Downscaler <- tosComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Downscaler_ensmean <- setDT(tasComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]
tosComb_Downscaler_ensmean <- setDT(tosComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]

# Aggregate - Model
DHWtas_Model <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
DHWtos_Model <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
tasBias_Model <- setDT(tasBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]
tosBias_Model <- setDT(tosBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]

tasComb_Model <- DHWtas_Model %>%
  left_join(tasBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tasComb_Model <- tasComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Model <- DHWtos_Model %>%
  left_join(tosBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tosComb_Model <- tosComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Model_ensmean <- setDT(tasComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]
tosComb_Model_ensmean <- setDT(tosComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]

# Aggregate - GBRMPA
DHWtas_GBRMPA <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                    by=c("Longitude","Latitude","GBRMPA","Downscaler")]
DHWtos_GBRMPA <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                        Max=mean(Max),
                                        Counts_over_DHW4=mean(Counts_over_DHW4),
                                        Counts_over_DHW8=mean(Counts_over_DHW8),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMax=mean(Obs_Max),
                                        ObsDHW4=mean(Obs_Counts_over_DHW4),
                                        ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                    by=c("Longitude","Latitude","GBRMPA","Downscaler")]
tasBias_GBRMPA <- setDT(tasBias)[, .(Mean=mean(Mean),
                                     Min=mean(Min),
                                     Max=mean(Max),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMin=mean(Obs_Min),
                                     ObsMax=mean(Obs_Max)),
                                 by=c("Longitude","Latitude","GBRMPA","Downscaler")]
tosBias_GBRMPA <- setDT(tosBias)[, .(Mean=mean(Mean),
                                     Min=mean(Min),
                                     Max=mean(Max),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMin=mean(Obs_Min),
                                     ObsMax=mean(Obs_Max)),
                                 by=c("Longitude","Latitude","GBRMPA","Downscaler")]

tasComb_GBRMPA <- DHWtas_GBRMPA %>%
  left_join(tasBias_GBRMPA, by = c("Longitude", "Latitude", "GBRMPA","Downscaler"))
tasComb_GBRMPA <- setDT(tasComb_GBRMPA)[GBRMPA %in% c("Green Zone", "Yellow Zone","Dark Blue Zone", "Light Blue Zone")]
tasComb_GBRMPA$GBRMPA <- factor(tasComb_GBRMPA$GBRMPA,
                                levels=c("Green Zone", "Yellow Zone", "Dark Blue Zone", "Light Blue Zone"),
                                labels=c("Green Zone", "Yellow Zone", "Dark Blue Zone", "Light Blue Zone"))
tasComb_GBRMPA <- tasComb_GBRMPA[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_GBRMPA <- DHWtos_GBRMPA %>%
  left_join(tosBias_GBRMPA, by = c("Longitude", "Latitude", "GBRMPA","Downscaler"))
tosComb_GBRMPA <- setDT(tosComb_GBRMPA)[GBRMPA %in% c("Green Zone", "Yellow Zone", "Dark Blue Zone", "Light Blue Zone")]
tosComb_GBRMPA$GBRMPA <- factor(tosComb_GBRMPA$GBRMPA,
                                levels=c("Green Zone", "Yellow Zone", "Dark Blue Zone", "Light Blue Zone"),
                                labels=c("Green Zone", "Yellow Zone", "Dark Blue Zone", "Light Blue Zone"))
tosComb_GBRMPA <- tosComb_GBRMPA[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_GBRMPA_ensmean <- setDT(tasComb_GBRMPA)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                    DHW_Max=mean(Max.x, na.rm=T),
                                                    DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                    DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                    SST_Mean=mean(Mean.y, na.rm=T),
                                                    SST_Min=mean(Min, na.rm=T),
                                                    SST_Max=mean(Max.y, na.rm=T),
                                                    SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                    SST_ObsMin=mean(ObsMin, na.rm=T),
                                                    SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                by=c("GBRMPA","Downscaler")]
tosComb_GBRMPA_ensmean <- setDT(tosComb_GBRMPA)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                    DHW_Max=mean(Max.x, na.rm=T),
                                                    DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                    DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                    SST_Mean=mean(Mean.y, na.rm=T),
                                                    SST_Min=mean(Min, na.rm=T),
                                                    SST_Max=mean(Max.y, na.rm=T),
                                                    SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                    SST_ObsMin=mean(ObsMin, na.rm=T),
                                                    SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                by=c("GBRMPA","Downscaler")]

### ...20) Supporting stats ####
### ...20.1) Variance ####
tasComb_stats <- tasComb_Model
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(4,1,2,3)]
colnames(tasComb_variance) <- c("Variable","Model","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_Model
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(4,1,2,3)]
colnames(tosComb_variance) <- c("Variable","Model","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable ~ Model, value.var = "Value")

### ...20.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_Model
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(3,1,2)]
colnames(tasComb_dist) <- c("Variable","Model","Distance")

tosComb_dist <- tosComb_Model
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(3,1,2)]
colnames(tosComb_dist) <- c("Variable","Model","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable ~ Model, value.var = "Value")

### ...20.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/TableS3_stats_BC.csv"),
          row.names=F)

### ...20.4) GBR Marine Parks stats ####
### ...20.4.1) Variance ####
tasComb_stats <- tasComb_GBRMPA
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBRMPA")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(5,1:4)]
colnames(tasComb_variance) <- c("Variable","Model","Park zoning","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_GBRMPA
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBRMPA")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(5,1:4)]
colnames(tosComb_variance) <- c("Variable","Model","Park zoning","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model", "Park zoning"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable + `Park zoning` ~ Model, value.var = "Value")

### ...20.4.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_GBRMPA
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBRMPA")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(4,1:3)]
colnames(tasComb_dist) <- c("Variable","Model","Park zoning","Distance")


tosComb_dist <- tosComb_GBRMPA
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBRMPA")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(4,1:3)]
colnames(tosComb_dist) <- c("Variable","Model","Park zoning","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model", "Park zoning"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable + `Park zoning` ~ Model, value.var = "Value")

### ...20.4.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$`Park zoning` <- factor(StatsTable$`Park zoning`,
                                   levels=c("Green Zone",
                                            "Yellow Zone",
                                            "Dark Blue Zone",
                                            "Light Blue Zone"),
                                   labels=c("Green Zone",
                                            "Yellow Zone",
                                            "Dark Blue Zone",
                                            "Light Blue Zone"))
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable,`Park zoning`)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/TableS4_ParkZoning_stats_BC.csv"),
          row.names=F)

# B) GBR region stats ####
rm(list=ls())

gc()

source(paste0(workingDIR,"/CCAM_assessment_functions.R"))
source(paste0(workingDIR,"/plot_functions.R"))

# ...1) CCAM tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CCAM/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf_SST)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf_SST)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...2) CMIP6 tos data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CMIP6/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf_SST)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...3) Observational data ####
CCI <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:6] <- paste0("Obs_", colnames(CCI)[4:6])

# ...4) Summarise data ####
tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
tosFULL$ModelID <- as.factor(tosFULL$ModelID)
tosFULL <- sqldf::sqldf("SELECT * from tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
tosAGGR_Model <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tosAGGR_Downscaler <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tos_geoAGGR <- setDT(tosFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tos_geoAGGR$Diff_Mean <- tos_geoAGGR$Mean - tos_geoAGGR$ObsMean
tos_geoAGGR$Diff_Min <- tos_geoAGGR$Min - tos_geoAGGR$ObsMin
tos_geoAGGR$Diff_Max <- tos_geoAGGR$Max - tos_geoAGGR$ObsMax

gc()

# ...5) CCAM tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CCAM/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf_SST)
CCAM_CSIRO_tasFULL <- rbindlist(CCAM_CSIRO_tasFULL)
CCAM_UQ_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf_SST)
CCAM_UQ_tasFULL <- rbindlist(CCAM_UQ_tasFULL)

# ...6) CMIP6 tas data ####
files <- list.files(paste0(dataDIR,"/SST/TrendSummaryBC/CMIP6"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf_SST)
CMIP6_tasFULL <- rbindlist(CMIP6_tasFULL)

# ...7) Observational data ####
BARRA <- LoadData_ncdf_SST(paste0(dataDIR,"/SST/TrendSummary/Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:6] <- paste0("Obs_", colnames(BARRA)[4:6])

# ...8) Summarise data ####
tasFULL <- rbind(CCAM_CSIRO_tasFULL, CCAM_UQ_tasFULL, CMIP6_tasFULL)
tasFULL$ModelID <- as.factor(tasFULL$ModelID)
tasFULL <- sqldf::sqldf("SELECT * from tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
tasAGGR_Model <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                   Min=mean(Min),
                                   Max=mean(Max),
                                   ObsMean=mean(Obs_Mean),
                                   ObsMin=mean(Obs_Min),
                                   ObsMax=mean(Obs_Max)),
                                by=c("Year","ModelID","Downscaler")]
tasAGGR_Downscaler <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                        Min=mean(Min),
                                        Max=mean(Max),
                                        ObsMean=mean(Obs_Mean),
                                        ObsMin=mean(Obs_Min),
                                        ObsMax=mean(Obs_Max)),
                                     by=c("Year","Downscaler")]
tas_geoAGGR <- setDT(tasFULL)[,.(Mean=mean(Mean),
                                 Min=mean(Min),
                                 Max=mean(Max),
                                 ObsMean=mean(Obs_Mean),
                                 ObsMin=mean(Obs_Min),
                                 ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","Downscaler")]
tas_geoAGGR$Diff_Mean <- tas_geoAGGR$Mean - tas_geoAGGR$ObsMean
tas_geoAGGR$Diff_Min <- tas_geoAGGR$Min - tas_geoAGGR$ObsMin
tas_geoAGGR$Diff_Max <- tas_geoAGGR$Max - tas_geoAGGR$ObsMax

rm(list = grep("CCAM|CMIP6|CSIRO|UQ", ls(), value = TRUE))

gc()

# ...9) CCAM tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAMBC/"), full.names=T)

# Sort files
CCAM_tos <- files[grepl("tos", files)]
CCAM_CSIRO_tos <- CCAM_tos[grepl("CSIRO-CCAM10oc", CCAM_tos)]
CCAM_CSIRO_tos <- CCAM_CSIRO_tos[!grepl("CNRM|NorESM", CCAM_CSIRO_tos)] # Remove abnormal CSIRO models
CCAM_UQ_tos <- CCAM_tos[!grepl("CSIRO-CCAM10oc", CCAM_tos)]

# Load data
CCAM_CSIRO_tosFULL <- lapply(CCAM_CSIRO_tos, LoadData_ncdf)
CCAM_CSIRO_tosFULL <- rbindlist(CCAM_CSIRO_tosFULL)
CCAM_UQ_tosFULL <- lapply(CCAM_UQ_tos, LoadData_ncdf)
CCAM_UQ_tosFULL <- rbindlist(CCAM_UQ_tosFULL)

# ...10) CMIP6 tos DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6BC/"), full.names=T)

# Sort files
CMIP6_tos <- files[grepl("tos", files)]
CMIP6_tos <- CMIP6_tos[!grepl("OISST", CMIP6_tos)]

# Load data
CMIP6_tosFULL <- lapply(CMIP6_tos, LoadData_ncdf)
CMIP6_tosFULL <- rbindlist(CMIP6_tosFULL)

# ...11) Observational DHW data ####
CCI <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_ESACCI-L4_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
CCI <- CCI[,-c(4,5)]
colnames(CCI)[4:7] <- paste0("Obs_", colnames(CCI)[4:7])

# ...12) Summarise data ####
DHW_tosFULL <- rbind(CCAM_CSIRO_tosFULL, CCAM_UQ_tosFULL, CMIP6_tosFULL)
DHW_tosFULL$ModelID <- as.factor(DHW_tosFULL$ModelID)
DHW_tosFULL <- sqldf::sqldf("SELECT * from DHW_tosFULL LEFT JOIN
                        CCI USING (Longitude, Latitude, Year)")
DHW_tosAGGR_Model <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                           Max=mean(Max),
                                           Counts_over_DHW4=mean(Counts_over_DHW4),
                                           Counts_over_DHW8=mean(Counts_over_DHW8),
                                           ObsMean=mean(Obs_Mean),
                                           ObsMax=mean(Obs_Max),
                                           ObsDHW4=mean(Obs_Counts_over_DHW4),
                                           ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Year","ModelID","Downscaler")]
DHW_tosAGGR_Downscaler <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(Obs_Mean),
                                                ObsMax=mean(Obs_Max),
                                                ObsDHW4=mean(Obs_Counts_over_DHW4),
                                                ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                             by=c("Year","Downscaler")]
DHW_tos_geoAGGR <- setDT(DHW_tosFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                      by=c("Longitude","Latitude","Downscaler")]
DHW_tos_geoAGGR$Diff_Mean <- DHW_tos_geoAGGR$Mean - DHW_tos_geoAGGR$ObsMean
DHW_tos_geoAGGR$Diff_Min <- DHW_tos_geoAGGR$Min - DHW_tos_geoAGGR$ObsMin
DHW_tos_geoAGGR$Diff_Max <- DHW_tos_geoAGGR$Max - DHW_tos_geoAGGR$ObsMax

gc()

# ...13) CCAM tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CCAMBC/"), full.names=T)

# Sort files
CCAM_tas <- files[grepl("tas", files)]
CCAM_CSIRO_tas <- CCAM_tas[grepl("CSIRO-CCAM10oc", CCAM_tas)]
CCAM_CSIRO_tas <- CCAM_CSIRO_tas[!grepl("CNRM|NorESM", CCAM_CSIRO_tas)] # Remove abnormal CSIRO models
CCAM_UQ_tas <- CCAM_tas[!grepl("CSIRO-CCAM10oc", CCAM_tas)]

# Load data
CCAM_CSIRO_DHW_tasFULL <- lapply(CCAM_CSIRO_tas, LoadData_ncdf)
CCAM_CSIRO_DHW_tasFULL <- rbindlist(CCAM_CSIRO_DHW_tasFULL)
CCAM_UQ_DHW_tasFULL <- lapply(CCAM_UQ_tas, LoadData_ncdf)
CCAM_UQ_DHW_tasFULL <- rbindlist(CCAM_UQ_DHW_tasFULL)

# ...14) CMIP6 tas DHW data ####
files <- list.files(paste0(dataDIR,"/DHW/Summary_CMIP6BC/"), full.names=T)

# Sort files
CMIP6_tas <- files[grepl("tas", files)]
CMIP6_tas <- CMIP6_tas[!grepl("OISST", CMIP6_tas)]

# Load data
CMIP6_DHW_tasFULL <- lapply(CMIP6_tas, LoadData_ncdf)
CMIP6_DHW_tasFULL <- rbindlist(CMIP6_DHW_tasFULL)

# ...15) Observational DHW data ####
BARRA <- LoadData_ncdf(paste0(dataDIR,"/DHW/Summary_Obs/summary_trend_sst_BOM-BARRA_observation_noVariant_noRCM_aus-10i_10km_day_198001-201412_QLD.nc"))
BARRA <- BARRA[,-c(4,5)]
colnames(BARRA)[4:7] <- paste0("Obs_", colnames(BARRA)[4:7])

# ...16) Summarise data ####
DHW_tasFULL <- rbind(CCAM_CSIRO_DHW_tasFULL, CCAM_UQ_DHW_tasFULL, CMIP6_DHW_tasFULL)
DHW_tasFULL$ModelID <- as.factor(DHW_tasFULL$ModelID)
DHW_tasFULL <- sqldf::sqldf("SELECT * from DHW_tasFULL LEFT JOIN
                        BARRA USING (Longitude, Latitude, Year)")
DHW_tasAGGR_Model <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                           Max=mean(Max),
                                           Counts_over_DHW4=mean(Counts_over_DHW4),
                                           Counts_over_DHW8=mean(Counts_over_DHW8),
                                           ObsMean=mean(Obs_Mean),
                                           ObsMax=mean(Obs_Max),
                                           ObsDHW4=mean(Obs_Counts_over_DHW4),
                                           ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Year","ModelID","Downscaler")]
DHW_tasAGGR_Downscaler <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(Obs_Mean),
                                                ObsMax=mean(Obs_Max),
                                                ObsDHW4=mean(Obs_Counts_over_DHW4),
                                                ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                             by=c("Year","Downscaler")]
DHW_tas_geoAGGR <- setDT(DHW_tasFULL)[,.(Mean=mean(Mean),
                                         Max=mean(Max),
                                         Counts_over_DHW4=mean(Counts_over_DHW4),
                                         Counts_over_DHW8=mean(Counts_over_DHW8),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMax=mean(Obs_Max),
                                         ObsDHW4=mean(Obs_Counts_over_DHW4),
                                         ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                      by=c("Longitude","Latitude","Downscaler")]
DHW_tas_geoAGGR$Diff_Mean <- DHW_tas_geoAGGR$Mean - DHW_tas_geoAGGR$ObsMean
DHW_tas_geoAGGR$Diff_Min <- DHW_tas_geoAGGR$Min - DHW_tas_geoAGGR$ObsMin
DHW_tas_geoAGGR$Diff_Max <- DHW_tas_geoAGGR$Max - DHW_tas_geoAGGR$ObsMax

gc()

# ...17) Ensemble and geographic summary ####
# Ensemble means
# tas
DHW_tasDT_ensmean <- DHW_tasFULL[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tasDT_ensmean$ModelID <- factor(DHW_tasDT_ensmean$Downscaler,
                                    levels=c("CMIP6",
                                             "CSIRO-CCAM10oc",
                                             "CCAM10oc",
                                             "CCAM10"),
                                    labels=c("CMIP6",
                                             "ACS",
                                             "QldFCP-2-OC",
                                             "QldFCP-2"))

# tos
DHW_tosDT_ensmean <- DHW_tosFULL[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","Downscaler", "Year")]
DHW_tosDT_ensmean$ModelID <- factor(DHW_tosDT_ensmean$Downscaler,
                                    levels=c("CMIP6",
                                             "CSIRO-CCAM10oc",
                                             "CCAM10oc"),
                                    labels=c("CMIP6",
                                             "ACS",
                                             "QldFCP-2-OC"))

### ...18) Geographic subset for Reefs ####
# tas
DHW_tasDT_geoSubset <- geo_subset2(data=DHW_tasDT_ensmean,
                                   shp=GBRMPA)
DHW_tasDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                           MaxBias = Max - ObsMax,
                           DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                           DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tasDT_geoensmean <- DHW_tasDT_geoSubset[, .(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(ObsMean),
                                                ObsMax=mean(ObsMax),
                                                ObsDHW4=mean(ObsDHW4),
                                                ObsDHW8=mean(ObsDHW8),
                                                MeanBias=mean(MeanBias),
                                                MaxBias=mean(MaxBias),
                                                DHW4Bias=mean(DHW4Bias),
                                                DHW8Bias=mean(DHW8Bias)),
                                            by=c("Downscaler", "Year")]
DHW_tasDT_geoBias <- setDT(DHW_tasDT_geoSubset)[, .(Mean=mean(Mean),
                                                    Max=mean(Max),
                                                    Counts_over_DHW4=mean(Counts_over_DHW4),
                                                    Counts_over_DHW8=mean(Counts_over_DHW8),
                                                    ObsMean=mean(ObsMean),
                                                    ObsMax=mean(ObsMax),
                                                    ObsDHW4=mean(ObsDHW4),
                                                    ObsDHW8=mean(ObsDHW8),
                                                    MeanBias=mean(MeanBias),
                                                    MaxBias=mean(MaxBias),
                                                    DHW4Bias=mean(DHW4Bias),
                                                    DHW8Bias=mean(DHW8Bias)),
                                                by=c("Longitude","Latitude","Downscaler")]
DHW_tasDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                         grp_max = mean(MaxBias),
                         grp_DHW4 = mean(DHW4Bias),
                         grp_DHW8 = mean(DHW8Bias)), by = Downscaler]

# tos
DHW_tosDT_geoSubset <- geo_subset2(data=DHW_tosDT_ensmean,
                                   shp=GBRMPA)
DHW_tosDT_geoSubset[, `:=`(MeanBias = Mean - ObsMean,
                           MaxBias = Max - ObsMax,
                           DHW4Bias = Counts_over_DHW4 - ObsDHW4,
                           DHW8Bias = Counts_over_DHW8 - ObsDHW8)]

DHW_tosDT_geoensmean <- DHW_tosDT_geoSubset[, .(Mean=mean(Mean),
                                                Max=mean(Max),
                                                Counts_over_DHW4=mean(Counts_over_DHW4),
                                                Counts_over_DHW8=mean(Counts_over_DHW8),
                                                ObsMean=mean(ObsMean),
                                                ObsMax=mean(ObsMax),
                                                ObsDHW4=mean(ObsDHW4),
                                                ObsDHW8=mean(ObsDHW8),
                                                MeanBias=mean(MeanBias),
                                                MaxBias=mean(MaxBias),
                                                DHW4Bias=mean(DHW4Bias),
                                                DHW8Bias=mean(DHW8Bias)),
                                            by=c("Downscaler", "Year")]
DHW_tosDT_geoBias <- setDT(DHW_tosDT_geoSubset)[, .(Mean=mean(Mean),
                                                    Max=mean(Max),
                                                    Counts_over_DHW4=mean(Counts_over_DHW4),
                                                    Counts_over_DHW8=mean(Counts_over_DHW8),
                                                    ObsMean=mean(ObsMean),
                                                    ObsMax=mean(ObsMax),
                                                    ObsDHW4=mean(ObsDHW4),
                                                    ObsDHW8=mean(ObsDHW8),
                                                    MeanBias=mean(MeanBias),
                                                    MaxBias=mean(MaxBias),
                                                    DHW4Bias=mean(DHW4Bias),
                                                    DHW8Bias=mean(DHW8Bias)),
                                                by=c("Longitude","Latitude","Downscaler")]
DHW_tosDT_geoBias[, `:=`(grp_mean = median(MeanBias),
                         grp_max = median(MaxBias),
                         grp_DHW4 = median(DHW4Bias),
                         grp_DHW8 = median(DHW8Bias)), by = Downscaler]

gc()

load(paste0(dataDIR,"/RData/BiasComparison.RData"))
rm(list=setdiff(ls(), c("tasFULL", "tosFULL", 
                        "DHW_tasFULL","DHW_tosFULL",
                        "GBR_regions")))

gc()

# ...19) Join data ####
# 1) tas
tas_pts <- st_as_sf(tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBR_regions))
tas_joined <- st_join(tas_pts, GBR_regions)

tasBias <- setDT(tasFULL)
tasBias[, GBR_regions := tas_joined$Regional_u]

rm(tas_pts, tas_joined)
gc()

# 2) tos
tos_pts <- st_as_sf(tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBR_regions))
tos_joined <- st_join(tos_pts, GBR_regions)

tosBias <- setDT(tosFULL)
tosBias[, GBR_regions := tos_joined$Regional_u]

rm(tos_pts, tos_joined)
gc()

# 3) tas - DHW
tas_pts <- st_as_sf(DHW_tasFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tas_pts <- st_transform(tas_pts, st_crs(GBR_regions))
tas_joined <- st_join(tas_pts, GBR_regions)

DHW_tasBias <- setDT(DHW_tasFULL)
DHW_tasBias[, GBR_regions := tas_joined$Regional_u]

rm(tas_pts, tas_joined)
gc()

# 4) tos - DHW
tos_pts <- st_as_sf(DHW_tosFULL, coords=c("Longitude","Latitude"),
                    crs=4326)
tos_pts <- st_transform(tos_pts, st_crs(GBR_regions))
tos_joined <- st_join(tos_pts, GBR_regions)

DHW_tosBias <- setDT(DHW_tosFULL)
DHW_tosBias[, GBR_regions := tos_joined$Regional_u]

rm(tos_pts, tos_joined)
gc()

source(paste0(workingDIR,"/CCAM_assessment_functions.R"))

DHW_tosBias <- DHW_tosBias[!is.na(GBR_regions)]
tosBias <- tosBias[!is.na(GBR_regions)]

# Subset tas data to GBRMPA
DHW_tasBias <- DHW_tasBias[!is.na(GBR_regions)]
tasBias <- tasBias[!is.na(GBR_regions)]

# Relevel factors
DHW_tasBias$Downscaler <- factor(DHW_tasBias$Downscaler,
                                 levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
tasBias$Downscaler <- factor(tasBias$Downscaler,
                             levels=c("CCAM10","CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2","QldFCP-2-OC","ACS","CMIP6"))
DHW_tosBias$Downscaler <- factor(DHW_tosBias$Downscaler,
                                 levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                                 labels=c("QldFCP-2-OC","ACS","CMIP6"))
tosBias$Downscaler <- factor(tosBias$Downscaler,
                             levels=c("CCAM10oc","CSIRO-CCAM10oc","CMIP6"),
                             labels=c("QldFCP-2-OC","ACS","CMIP6"))

# Aggregate - Downscaler
DHWtas_Downscaler <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
DHWtos_Downscaler <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                            Max=mean(Max),
                                            Counts_over_DHW4=mean(Counts_over_DHW4),
                                            Counts_over_DHW8=mean(Counts_over_DHW8),
                                            ObsMean=mean(Obs_Mean),
                                            ObsMax=mean(Obs_Max),
                                            ObsDHW4=mean(Obs_Counts_over_DHW4),
                                            ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                        by=c("Longitude","Latitude","Downscaler")]
tasBias_Downscaler <- setDT(tasBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]
tosBias_Downscaler <- setDT(tosBias)[, .(Mean=mean(Mean),
                                         Min=mean(Min),
                                         Max=mean(Max),
                                         ObsMean=mean(Obs_Mean),
                                         ObsMin=mean(Obs_Min),
                                         ObsMax=mean(Obs_Max)),
                                     by=c("Longitude","Latitude","Downscaler")]

tasComb_Downscaler <- DHWtas_Downscaler %>%
  left_join(tasBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tasComb_Downscaler <- tasComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Downscaler <- DHWtos_Downscaler %>%
  left_join(tosBias_Downscaler, by = c("Longitude", "Latitude", "Downscaler"))
tosComb_Downscaler <- tosComb_Downscaler[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Downscaler_ensmean <- setDT(tasComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]
tosComb_Downscaler_ensmean <- setDT(tosComb_Downscaler)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                            DHW_Max=mean(Max.x, na.rm=T),
                                                            DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                            DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                            SST_Mean=mean(Mean.y, na.rm=T),
                                                            SST_Min=mean(Min, na.rm=T),
                                                            SST_Max=mean(Max.y, na.rm=T),
                                                            SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                            SST_ObsMin=mean(ObsMin, na.rm=T),
                                                            SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                                        by=c("Downscaler")]

# Aggregate - Model
DHWtas_Model <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
DHWtos_Model <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                       Max=mean(Max),
                                       Counts_over_DHW4=mean(Counts_over_DHW4),
                                       Counts_over_DHW8=mean(Counts_over_DHW8),
                                       ObsMean=mean(Obs_Mean),
                                       ObsMax=mean(Obs_Max),
                                       ObsDHW4=mean(Obs_Counts_over_DHW4),
                                       ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                   by=c("Longitude","Latitude","ModelID","Downscaler")]
tasBias_Model <- setDT(tasBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]
tosBias_Model <- setDT(tosBias)[, .(Mean=mean(Mean),
                                    Min=mean(Min),
                                    Max=mean(Max),
                                    ObsMean=mean(Obs_Mean),
                                    ObsMin=mean(Obs_Min),
                                    ObsMax=mean(Obs_Max)),
                                by=c("Longitude","Latitude","ModelID","Downscaler")]

tasComb_Model <- DHWtas_Model %>%
  left_join(tasBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tasComb_Model <- tasComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_Model <- DHWtos_Model %>%
  left_join(tosBias_Model, by = c("Longitude", "Latitude", "ModelID","Downscaler"))
tosComb_Model <- tosComb_Model[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_Model_ensmean <- setDT(tasComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]
tosComb_Model_ensmean <- setDT(tosComb_Model)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                                  DHW_Max=mean(Max.x, na.rm=T),
                                                  DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                                  DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                                  SST_Mean=mean(Mean.y, na.rm=T),
                                                  SST_Min=mean(Min, na.rm=T),
                                                  SST_Max=mean(Max.y, na.rm=T),
                                                  SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                                  SST_ObsMin=mean(ObsMin, na.rm=T),
                                                  SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                              by=c("ModelID")]

# Aggregate - GBR regions
DHWtas_GBR <- setDT(DHW_tasBias)[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","GBR_regions","Downscaler")]
DHWtos_GBR <- setDT(DHW_tosBias)[, .(Mean=mean(Mean),
                                     Max=mean(Max),
                                     Counts_over_DHW4=mean(Counts_over_DHW4),
                                     Counts_over_DHW8=mean(Counts_over_DHW8),
                                     ObsMean=mean(Obs_Mean),
                                     ObsMax=mean(Obs_Max),
                                     ObsDHW4=mean(Obs_Counts_over_DHW4),
                                     ObsDHW8=mean(Obs_Counts_over_DHW8)),
                                 by=c("Longitude","Latitude","GBR_regions","Downscaler")]
tasBias_GBR <- setDT(tasBias)[, .(Mean=mean(Mean),
                                  Min=mean(Min),
                                  Max=mean(Max),
                                  ObsMean=mean(Obs_Mean),
                                  ObsMin=mean(Obs_Min),
                                  ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","GBR_regions","Downscaler")]
tosBias_GBR <- setDT(tosBias)[, .(Mean=mean(Mean),
                                  Min=mean(Min),
                                  Max=mean(Max),
                                  ObsMean=mean(Obs_Mean),
                                  ObsMin=mean(Obs_Min),
                                  ObsMax=mean(Obs_Max)),
                              by=c("Longitude","Latitude","GBR_regions","Downscaler")]

tasComb_GBR <- DHWtas_GBR %>%
  left_join(tasBias_GBR, by = c("Longitude", "Latitude", "GBR_regions","Downscaler"))
tasComb_GBR <- tasComb_GBR[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tasComb_GBR$GBR <- factor(tasComb_GBR$GBR,
                          levels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"),
                          labels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"))
tosComb_GBR <- DHWtos_GBR %>%
  left_join(tosBias_GBR, by = c("Longitude", "Latitude", "GBR_regions","Downscaler"))
tosComb_GBR <- tosComb_GBR[!is.na(Mean.y)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.
tosComb_GBR$GBR <- factor(tosComb_GBR$GBR,
                          levels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"),
                          labels=c("Far Northern Management Area",
                                   "Cairns/Cooktown Management Area",
                                   "Townsville/Whitsunday Management Area",
                                   "Mackay/Capricorn Management Area"))

tasComb_GBR_ensmean <- setDT(tasComb_GBR)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                              DHW_Max=mean(Max.x, na.rm=T),
                                              DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                              DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                              SST_Mean=mean(Mean.y, na.rm=T),
                                              SST_Min=mean(Min, na.rm=T),
                                              SST_Max=mean(Max.y, na.rm=T),
                                              SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                              SST_ObsMin=mean(ObsMin, na.rm=T),
                                              SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                          by=c("GBR","Downscaler")]
tosComb_GBR_ensmean <- setDT(tosComb_GBR)[, .(DHW_Mean=mean(Mean.x, na.rm=T),
                                              DHW_Max=mean(Max.x, na.rm=T),
                                              DHW_ObsMean=mean(ObsMean.x, na.rm=T),
                                              DHW_ObsMax=mean(ObsMax.x, na.rm=T),
                                              SST_Mean=mean(Mean.y, na.rm=T),
                                              SST_Min=mean(Min, na.rm=T),
                                              SST_Max=mean(Max.y, na.rm=T),
                                              SST_ObsMean=mean(ObsMean.y, na.rm=T),
                                              SST_ObsMin=mean(ObsMin, na.rm=T),
                                              SST_ObsMax=mean(ObsMax.y, na.rm=T)),
                                          by=c("GBR","Downscaler")]

### ...20) Supporting stats ####
### ...2.1) GBR regions
### ...2.1.1) Variance ####
tasComb_stats <- tasComb_GBR
tasComb_stats$SST_MeanBias <- tasComb_stats$Mean.y - tasComb_stats$ObsMean.y
tasComb_stats$DHW_MeanBias <- tasComb_stats$Mean.x - tasComb_stats$ObsMean.x
tasComb_stats <- tasComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_variance <- setDT(tasComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBR_regions")]
tasComb_variance$Variable <- "NST"
tasComb_variance <- tasComb_variance[,c(5,1:4)]
colnames(tasComb_variance) <- c("Variable","Model","GBR region","Temperature variance", "DHW variance")

tosComb_stats <- tosComb_GBR
tosComb_stats$SST_MeanBias <- tosComb_stats$Mean.y - tosComb_stats$ObsMean.y
tosComb_stats$DHW_MeanBias <- tosComb_stats$Mean.x - tosComb_stats$ObsMean.x
tosComb_stats <- tosComb_stats[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_variance <- setDT(tosComb_stats)[, .(SST_var = var(SST_MeanBias, na.rm=T),
                                             DHW_var = var(DHW_MeanBias, na.rm=T)),
                                         by=c("Downscaler","GBR_regions")]
tosComb_variance$Variable <- "SST"
tosComb_variance <- tosComb_variance[,c(5,1:4)]
colnames(tosComb_variance) <- c("Variable","Model","GBR region","Temperature variance", "DHW variance")

VarianceStats <- rbind(tasComb_variance, tosComb_variance)

# long to wide conversion
VarianceStats <- melt(VarianceStats, id.vars = c("Variable", "Model", "GBR region"), 
                      measure.vars = c("Temperature variance",
                                       "DHW variance"),
                      variable.name = "Metric", value.name = "Value")

VarianceStats[, Variable := paste(Variable, Metric, sep = "-")]

VarianceStats <- dcast(VarianceStats, Variable + `GBR region` ~ Model, value.var = "Value")

### ...2.1.2) Centroid distance to 0 ####
tasComb_dist <- tasComb_GBR
tasComb_dist$SST_MeanBias <- tasComb_dist$Mean.y - tasComb_dist$ObsMean.y
tasComb_dist$DHW_MeanBias <- tasComb_dist$Mean.x - tasComb_dist$ObsMean.x
tasComb_dist <- tasComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tasComb_dist <- setDT(tasComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBR_regions")]
tasComb_dist$Variable <- "NST"
tasComb_dist <- tasComb_dist[,c(4,1:3)]
colnames(tasComb_dist) <- c("Variable","Model","GBR region","Distance")


tosComb_dist <- tosComb_GBR
tosComb_dist$SST_MeanBias <- tosComb_dist$Mean.y - tosComb_dist$ObsMean.y
tosComb_dist$DHW_MeanBias <- tosComb_dist$Mean.x - tosComb_dist$ObsMean.x
tosComb_dist <- tosComb_dist[!is.na(SST_MeanBias)] # Clean grids where CMIP6 data are unavailable for CMIP6 summary. Other downscalers unaffected.

tosComb_dist <- setDT(tosComb_dist)[, .(dist=mean(sqrt(SST_MeanBias^2 + DHW_MeanBias^2))),
                                    by=c("Downscaler","GBR_regions")]
tosComb_dist$Variable <- "SST"
tosComb_dist <- tosComb_dist[,c(4,1:3)]
colnames(tosComb_dist) <- c("Variable","Model","GBR region","Distance")

DistStats <- rbind(tasComb_dist, tosComb_dist)

# long to wide conversion
DistStats <- melt(DistStats, id.vars = c("Variable", "Model", "GBR region"), 
                  measure.vars = "Distance",
                  variable.name = "Metric", value.name = "Value")

DistStats[, Variable := paste(Variable, Metric, sep = "-")]

DistStats <- dcast(DistStats, Variable + `GBR region` ~ Model, value.var = "Value")

### ...2.1.3) Merge stats ####
StatsTable <- rbind(VarianceStats, DistStats)
StatsTable$`GBR region` <- factor(StatsTable$`GBR region`,
                                  levels=c("Far Northern Management Area",
                                           "Cairns/Cooktown Management Area",
                                           "Townsville/Whitsunday Management Area",
                                           "Mackay/Capricorn Management Area"),
                                  labels=c("Far Northern Management Area",
                                           "Cairns/Cooktown Management Area",
                                           "Townsville/Whitsunday Management Area",
                                           "Mackay/Capricorn Management Area"))
StatsTable$Variable <- factor(StatsTable$Variable,
                              levels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"),
                              labels=c("NST-Temperature variance",
                                       "NST-DHW variance",
                                       "NST-Distance",
                                       "SST-Temperature variance",
                                       "SST-DHW variance",
                                       "SST-Distance"))
StatsTable <- StatsTable[order(Variable,`GBR region`)]

write.csv(StatsTable, file=paste0(resultsDIR,"/Tables/TableS5_GBRregion_stats_BC.csv"),
          row.names=F)

### Extra analysis - DHW caveats ####
# Set seed for reproducibility
set.seed(123)

# Generate time-series data
start_date <- as.Date("1950-01-01")
end_date <- as.Date("2020-12-31")
dates <- seq.Date(start_date, end_date, by = "day")

# Generate Dataset A (reference dataset)
dataset_A <- data.frame(date = dates,
  temperature = 15 + 5 * sin(2 * pi * as.numeric(format(dates, "%j")) / 365) + rnorm(length(dates), mean = 0, sd = 1))

# Generate Dataset B (low raw bias compared to A)
dataset_B <- dataset_A %>%
  mutate(temperature = temperature + rnorm(n(), mean = 0.1, sd = 0.2)) # Reduced bias with smaller variability

# Generate Dataset C (raw bias centred around 2 with stochastic noise)
dataset_C <- dataset_A %>%
  mutate(temperature = temperature + rnorm(n(), mean = 2, sd = 1)) # Bias centred around 2 with noise

# Function to calculate day-of-year climatology
calculate_climatology <- function(data, start_year, end_year) {
  data %>%
    filter(format(date, "%Y") >= start_year & format(date, "%Y") <= end_year) %>%
    mutate(doy = as.numeric(format(date, "%j"))) %>%
    group_by(doy) %>%
    summarise(climatology = mean(temperature, na.rm = TRUE))
}

# Calculate climatology for each dataset (1950-1980)
climatology_A <- calculate_climatology(dataset_A, 1950, 1980)
climatology_B <- calculate_climatology(dataset_B, 1950, 1980)
climatology_C <- calculate_climatology(dataset_C, 1950, 1980)

# Function to calculate anomalies
calculate_anomalies <- function(data, climatology) {
  data %>%
    mutate(doy = as.numeric(format(date, "%j"))) %>%
    left_join(climatology, by = "doy") %>%
    mutate(anomaly = temperature - climatology) %>%
    select(date, temperature, anomaly)
}

# Calculate anomalies for each dataset
anomalies_A <- calculate_anomalies(dataset_A, climatology_A)
anomalies_B <- calculate_anomalies(dataset_B, climatology_B)
anomalies_C <- calculate_anomalies(dataset_C, climatology_C)

# Adjust Dataset B and C anomalies to reduce range and match Dataset A's anomaly metric
adjust_bias <- function(anomalies, reference_anomalies, scale_factor = 0.5) {
  mean_diff <- mean(reference_anomalies$anomaly, na.rm = TRUE) - mean(anomalies$anomaly, na.rm = TRUE)
  anomalies %>%
    mutate(adjusted_anomaly = (anomaly + mean_diff) * scale_factor)
}

adjusted_anomalies_B <- adjust_bias(anomalies_B, anomalies_A)
adjusted_anomalies_C <- adjust_bias(anomalies_C, anomalies_A)

# Calculate raw bias for Dataset B and C compared to Dataset A
raw_bias_B <- dataset_B %>%
  mutate(raw_bias = temperature - dataset_A$temperature)

raw_bias_C <- dataset_C %>%
  mutate(raw_bias = temperature - dataset_A$temperature)

# Function to calculate Perkins Skill Score
calculate_pss <- function(reference, comparison, bins = 100) {
  # Determine the combined range of the reference and comparison datasets
  combined_range <- range(c(reference, comparison), na.rm = TRUE)
  
  # Create histograms for the reference and comparison datasets with the same breaks
  hist_ref <- hist(reference, breaks = seq(combined_range[1], combined_range[2], length.out = bins + 1), plot = FALSE)
  hist_comp <- hist(comparison, breaks = hist_ref$breaks, plot = FALSE)
  
  # Calculate the PDFs (normalised densities)
  pdf_ref <- hist_ref$counts / sum(hist_ref$counts)
  pdf_comp <- hist_comp$counts / sum(hist_comp$counts)
  
  # Calculate the Perkins Skill Score
  pss <- sum(pmin(pdf_ref, pdf_comp))
  return(pss)
}

# Calculate Perkins Skill Score for Dataset B and C using Dataset A as reference
pss_B <- calculate_pss(dataset_A$temperature, dataset_B$temperature)
pss_C <- calculate_pss(dataset_A$temperature, dataset_C$temperature)

# Print Perkins Skill Scores
cat("Perkins Skill Score for Dataset B (vs Dataset A):", pss_B, "\n")
cat("Perkins Skill Score for Dataset C (vs Dataset A):", pss_C, "\n")

# Plot anomalies for visual comparison
plot_anomalies <- function(anomalies, title, use_adjusted = FALSE) {
  ggplot(anomalies, aes(x = date, y = if (use_adjusted) adjusted_anomaly else anomaly)) +
    geom_line(alpha = 0.5) +
    geom_hline(yintercept=0, linetype=2) +
    labs(title = title, x = "Date", y = if (use_adjusted) "Anomaly (°C)" else "Anomaly (°C)") +
    theme_Publication() +
    scale_x_date(expand=c(0,0)) +
    scale_y_continuous(expand=c(0,0))
}

plot_A <- ggplot() +
  geom_line(data=dataset_A, aes(x=date, y=temperature), 
            alpha=0.3) +
  scale_x_date(expand=c(0,0)) +
  scale_y_continuous(expand=c(0,0)) +
  theme_Publication()  +
  labs(x = "Date", y = "Temperature (°C)") +
  ggtitle("Reference data")
plot_B <- plot_anomalies(adjusted_anomalies_B, "Dataset A Anomalies", use_adjusted = TRUE)
plot_C <- plot_anomalies(adjusted_anomalies_C, "Dataset B Anomalies", use_adjusted = TRUE)

# Plot raw bias for visual comparison
plot_raw_bias <- function(raw_bias, title) {
  ggplot(raw_bias, aes(x = date, y = raw_bias)) +
    geom_line(alpha = 0.5) +
    geom_hline(yintercept=0, linetype=2) +
    labs(title = title, x = "Date", y = "Raw Bias (°C)") +
    theme_Publication() +
    scale_x_date(expand=c(0,0)) +
    scale_y_continuous(expand=c(0,0))
}

plot_bias_B <- plot_raw_bias(raw_bias_B, "Raw Bias: (Dataset A - Reference)")
plot_bias_C <- plot_raw_bias(raw_bias_C, "Raw Bias: (Dataset B - Reference)")

# Combine anomaly and raw bias plots into column panels
combined_B <- grid.arrange(plot_bias_B, plot_B, ncol = 2, top = "Dataset A: Raw Bias and Anomalies (Perkins = 0.97)")
combined_C <- grid.arrange(plot_bias_C, plot_C, ncol = 2, top = "Dataset B: Raw Bias and Anomalies (Perkins = 0.75)")

# Display all combined plots
combined <- grid.arrange(plot_A, combined_B, combined_C, ncol = 1, top = "Comparison of Raw Bias and Anomalies Across Datasets")

ggsave(file=paste0(resultsDIR,"/Figures/FigS12_DHWtest.tif"),
       plot=combined,
       height=300, width=450, units="mm", device="tiff", dpi=300, compression="lzw")
