library(ggplot2)
library(sf)
library(car)
library(data.table)
library("tidyverse")
library(broom)
library(tidystats)
library(basemaps)
library(ggrepel)
library(gglm)
library(patchwork)
library(rstatix)
library(gt)
library(gtsummary)
library(scales)
library(ggnewscale)
# library(scales)

raw_housing <- read.csv("raw/housing.csv", na.strings = c("", " ", "  "))
raw_housing.count <- nrow(raw_housing)
housing.prefiltered <- read_sf("housing_post_gis/housing.shp")
rejected <- raw_housing[!(raw_housing$SF_id %in% housing.prefiltered$SF_id), ]
census_tracts <- read_sf("housing_post_gis/census_tracts.shp")
QRH_shape <- read_sf("housing_post_gis/QRH.shp")


UPPER_THRESHOLD <- 3000
LOWER_THRESHOLD <- 400

t <- quantile(housing.prefiltered$price, c(0.025,.975))
UPPER_THRESHOLD <- t[[2]]
LOWER_THRESHOLD <- t[[1]]
YEAR_LOWER_THRESHOLD <- 2015
YEAR_UPPER_THRESHOLD <- 2030
cut_lower <- nrow(raw_housing[housing.prefiltered$price <= LOWER_THRESHOLD, ])
cut_higher <- nrow(raw_housing[housing.prefiltered$price >= UPPER_THRESHOLD, ])

cut_year_lower <- nrow(housing.prefiltered[housing.prefiltered$year < YEAR_LOWER_THRESHOLD, ])
cut_year_higher <- nrow(housing.prefiltered[housing.prefiltered$year > YEAR_UPPER_THRESHOLD, ])

# housing <- housing.prefiltered[housing.prefiltered$price >= LOWER_THRESHOLD & housing.prefiltered$price <= UPPER_THRESHOLD,]
housing <- housing.prefiltered |> 
  filter(
    LOWER_THRESHOLD <= price & price <= UPPER_THRESHOLD
  ) |> 
  filter(YEAR_LOWER_THRESHOLD <= year & year <= YEAR_UPPER_THRESHOLD)
# housing <- housing[housing$price >= LOWER_THRESHOLD & housing$price <= UPPER_THRESHOLD]
housing$dist_rem <- ifelse(housing$dist_rem < 0, NA, housing$dist_rem)
housing$dist_metro <- ifelse(housing$dist_metro < 0, NA, housing$dist_metro)
housing$dist_rapid <- ifelse(housing$dist_rapid < 0, NA, housing$dist_rapid)
housing$has_transit <- !is.na(housing$dist_rapid)
housing$has_rem <- !is.na(housing$dist_rem)
housing$has_metro <- !is.na(housing$dist_metro)
housing$start_date <- as.Date(housing$start_date)
housing$end_date <- as.Date(housing$end_date)

housing$ANNEE_CONS <- ifelse(housing$ANNEE_CONS < 0, NA, housing$ANNEE_CONS)
housing$created_at <- as.Date(housing$created_at)
housing$updated_at <- as.Date(housing$updated_at)
housing$in.montreal <- !is.na(housing$nom_arr)
housing$nom_arr <- ifelse(is.na(housing$nom_arr), housing$nom_qr, housing$nom_arr)
housing$nom_qr <- as.factor(housing$nom_qr)
housing$no_qr <- as.factor(housing$no_qr)
housing$nom_arr <- as.factor(housing$nom_arr)
housing$nom_mun <- as.factor(housing$nom_mun)
housing$lease.duration <- (housing$end_date - housing$start_date)



QRH_shape$Renter.percentage <- QRH_shape$Renter / QRH_shape$TotPrivTen * 100
QRH_shape$Owner.percentage <- QRH_shape$Owner / QRH_shape$TotPrivTen * 100

to_numeric <- c("trans_cov", "green_area", "green_cov")

QRH_shape$trans_cov <- QRH_shape$trans_cov |> as.numeric()
QRH_shape$green_cov <- QRH_shape$green_cov |> as.numeric()
QRH_shape$green_area <- QRH_shape$green_area |> as.numeric()
QRH_shape$trans_cov <- ifelse(QRH_shape$trans_cov > 100, 100, QRH_shape$trans_cov)
QRH_shape$trans_cov <- ifelse(is.na(QRH_shape$trans_cov), 0, QRH_shape$trans_cov)
QRH_shape$green_cov <- ifelse(is.na(QRH_shape$green_cov), 0, QRH_shape$green_cov)
QRH_shape$in.montreal <- !is.na(QRH_shape$nom_arr)
QRH_shape$InCoreNeed.percentage <- 
  QRH_shape$InCoreNeed / QRH_shape$TCoreHNeed * 100

QRH_shape$PopDens <- QRH_shape$Pop21/(st_area(QRH_shape))

get_nom_arr <- function(x) {
  QRH_shape[!is.na(QRH_shape$no_arr) & QRH_shape$no_arr == x, ]$nom_arr |> unique()
}

get_no_arr <-function(x) {
  QRH_shape[!is.na(QRH_shape$nom_arr) & QRH_shape$nom_arr == x, ]$no_arr |> unique()
}

x <- aggregate(price ~ no_qr, housing, length, na.action = na.pass)
colnames(x) <- c("no_qr", "regCount")
price_agg <- aggregate(price ~ no_qr, housing, mean)
QRH_shape <- QRH_shape |> 
  left_join(price_agg, by=join_by(no_qr)) |>
  left_join(x, by=join_by(no_qr))

QRH_shape$regCount <- ifelse(is.na(QRH_shape$regCount), 0, QRH_shape$regCount)

census_tracts.regCount <- aggregate(price ~ CTUID, housing, length, na.action = na.pass)
colnames(census_tracts.regCount) <- c("CTUID", "regCount")
census_tracts.price_aggregation <- aggregate(price ~ CTUID, housing, mean)
census_tracts <- 
  census_tracts |> 
  left_join(census_tracts.price_aggregation,by=join_by(CTUID)) |>
  left_join(census_tracts.regCount,by=join_by(CTUID))
census_tracts$Renter.percentage <- 
  census_tracts$Renter / census_tracts$TotPrivTen * 100
census_tracts$Owner.percentage <- 
  census_tracts$Owner / census_tracts$TotPrivTen * 100
census_tracts$InCoreNeed.percentage <- 
  census_tracts$InCoreNeed / census_tracts$TCoreHNeed * 100

# st_crs(census_tracts) <- st_crs(QRH_shape)
census_tracts <- st_transform(census_tracts, st_crs(QRH_shape))


mtl_bbox <- st_transform(
  st_as_sfc(
    st_bbox(QRH_shape, crs=st_crs(QRH_shape))
  ), 3857) |> st_bbox()


mtl_coord_sf <- coord_sf(
  crs= 3857,
  xlim = c(mtl_bbox["xmin"], mtl_bbox["xmax"]),
  ylim = c(mtl_bbox["ymin"], mtl_bbox["ymax"]),
  expand = FALSE
)


qrh_base_map <- ggplot(data=QRH_shape) +
  basemap_gglayer(mtl_bbox, map_service="osm", map_type = "streets") +
  scale_fill_identity() +
  new_scale_fill()


# QRH_shape[QRH_shape$regCount == 0, 31:45] <- NA

plural <- function(x, plural, singular = "") {
	return(ifelse(x != 1, plural, singular))
}

get_coord_sf <- function(qr_id = NULL) {
	if (!is.null(qr_id)) {
		feature <- QRH_shape[QRH_shape$no_qr == qr_id, ]
	} else {
		feature <- QRH_shape
	}

	bounding_box <- st_bbox(feature)
	xlimits <- c(bounding_box[["xmin"]], bounding_box[["xmax"]])
	ylimits <- c(bounding_box[["ymin"]], bounding_box[["ymax"]])
	return(coord_sf(crs = st_crs(feature), xlim = xlimits, ylim = ylimits, expand = FALSE))
}

yearly_max <- aggregate(price ~ year, housing, max)
yearly_min <- aggregate(price ~ year, housing, min)

has_appliance <- nrow(raw_housing[!is.na(raw_housing$appliance_selected), ])
has_parking <- nrow(raw_housing[(!is.na(raw_housing$indoor_par)) | (!is.na(raw_housing$outdoor_pa)), ])


plot_qr <- function(qr_id) {
	feature <- montreal[montreal$no_qr == qr_id, ]
	x <- ggplot(data = montreal) +
		geom_sf(data = montreal) +
		geom_sf(
			data = feature,
			fill = "white"
		) +
		get_coord_sf(qr_id)
	return(x)
}


# Source - https://stackoverflow.com/a/5587781
# Posted by Chase, modified by community. See post 'Timeline' for change history
# Retrieved 2026-12-18, License - CC BY-SA 3.0

lmp <- function (modelobject) {
  if (class(modelobject) != "lm") stop("Not an object of class 'lm' ")
  f <- summary(modelobject)$fstatistic
  p <- pf(f[1],f[2],f[3],lower.tail=F)
  attributes(p) <- NULL
  return(p)
}
