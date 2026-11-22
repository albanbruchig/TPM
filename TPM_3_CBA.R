# =============================================================================
# Transport Planning Methods 2026 - Part 3: Cost-benefit analysis (CBA)
# Group E
#
# Structure follows the course template (Xuan He, IVT-ETH):
#   0) Paths and parameters
#   1) Load necessary data
#   2) Generate OD matrix with demand
#        a) one network node per NPVM zone
#        b) OD matrix node-to-node with demand
#        c) mode shares
#   3) Travel times, distances and car costs
#   4) Assignment of car demand to the network
#   5) Vehicle kilometres
#   6) Assessment of project impacts, for each project:
#        1) execute the change   2) new travel times / costs
#        3) mode share impacts (pivot point with the elasticities of 2.3)
#        4) assignment and vehicle km   5) CBA
#        6a tunnel, 6b speed reduction, 6c parking pricing, 6d PT fare
#   7) Comparison of the projects and sensitivity analysis
#
# Unit values come from the VSS standards SN 641 820 ff. (cited at each value).
# All monetary values are converted to the price level of `price_year`.
# Sign convention: positive = benefit, negative = cost.
# =============================================================================

library(tidyverse)
library(data.table)
library(sf)
library(ggplot2)
library(units)
library(dodgr)

##### ----0) Define paths  #####
# The script needs four inputs. ADJUST the paths to where the files are on your computer.
path_data       <- "/Users/albanbruchig/Documents/School/ETHZ/Fall/Transport Planning Methods/"
od_file         <- file.path(path_data, "OD_matrix.csv")              # 1) course material for Part 3
network_file    <- file.path(path_data, "network.rds")                # 2) course material for Part 3
zone_dir        <- file.path(path_data, "Materials_for_Trip Generation") # 3) folder with NPVM2010MetroZH.shp
                                                                       #    (+ .shx, .dbf, .prj), as in Part 2
elasticity_file <- file.path(path_data, "output", "assignment_2_3", "weighted",
                             "all_elasticities.csv")                  # 4) written by our 2.3 script
out_dir <- file.path(path_data, "output", "assignment_3")             # results are written here
inputs  <- c(od_file, network_file, file.path(zone_dir, "NPVM2010MetroZH.shp"), elasticity_file)
if (any(!file.exists(inputs))) stop("Missing input file(s):\n", paste(inputs[!file.exists(inputs)], collapse = "\n"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Columns of OD_matrix.csv. NULL = detect automatically (printed in section 1).
col_from <- NULL   # origin zone
col_to   <- NULL   # destination zone
col_miv  <- NULL   # car (MIV) AADT
col_pt   <- NULL   # public transport (OeV) AADT
miv_unit <- "vehicles"   # "vehicles" (AADT) or "persons": persons are converted with the occupancy rate
zone_col <- "ID_Zo"      # zone ID in the shapefile; switched automatically if the OD file uses another ID


##### ----0b) Parameters (VSS standards)  #####
price_year <- 2024     # common price level of the CBA (SN 641 820, 49.2)

# Price-level factors to 2024. SN 641 822a, 641 824 and 641 828 adapt time,
# accident and health costs with nominal wages, other damages with the CPI.
#  - Nominal wages (BFS Swiss Wage Index): +1.6 % p.a. 2000-09, +0.7 % p.a.
#    2010-19, +0.8 % p.a. 2020-23 (EFV 2024), +1.8 % in 2024 (BFS)
#  - CPI (LIK, Dec 1982 = 100): 153.8 (2005), 167.7 (2023), +1.1 % in 2024
f_wage_2005 <- 1.016^4 * 1.007^10 * 1.008^4 * 1.018   # 2005 -> 2024, ~1.20
f_wage_2007 <- 1.016^2 * 1.007^10 * 1.008^4 * 1.018   # 2007 -> 2024, ~1.16
f_cpi_2005  <- 167.7 * 1.011 / 153.8                  # 2005 -> 2024, ~1.10

p <- list(
  # discounting and time frame
  discount_rate = 0.02,          # SN 641 821, 6 (sensitivity: 3 %)
  start_year    = 2027,          # first year of construction / implementation
  ref_year      = 2027,          # all flows are discounted to this year
  days_per_year = 365,           # AADT -> annual values
  # travel time (SN 641 822a)
  vtt        = 23.29 * f_wage_2007,  # CHF per person-hour, car, all purposes (Tab. 3, 2007 prices)
  vtt_growth = 0,                    # real growth of the VTT p.a. (0 = constant real value)
  occ_years  = c(2020, 2030),        # occupancy, all purposes (Tab. 10), constant after 2030
  occ_values = c(1.46, 1.43),
  # vehicle operating costs (template assumption)
  voc_per_km = 0.126,                # CHF/vkm
  # accidents (SN 641 824, simplified procedure, Tab. 10, incl. dark figures, 2005 prices)
  acc_rate  = c(highway = 49.7, in_town = 482.5, out_town = 221.2) / 1000 * f_wage_2005,  # CHF/vkm
  acc_trend = -0.02,                 # accident cost rates fall by 2 % p.a. (Ziffer 18)
  # noise (SN 641 828, 17, Tab. 1: passenger car, rent losses + health, 2005 prices)
  noise_rate  = 0.0096 * f_wage_2005,  # CHF/vkm, tunnel vkm excluded (Ziffer 17)
  noise_trend = 0.003,               # real change +0.3 % p.a. (Ziffer 16)
  # air pollution (SN 641 828, 21-24): car emission factors 2005 (Tab. 6), g/vkm
  ef_pm10 = 0.050, ef_nox = 0.32, ef_zinc = 0.0014,
  # unit costs CHF/t (Tab. 4): local damages by area + regional damages
  uc_pm10_health = c(built = 345000, undeveloped = 46000, regional = 260000) * f_wage_2005,
  uc_pm10_build  = c(built = 84000,  undeveloped = 11000, regional = 21000)  * f_cpi_2005,
  uc_nox  = 3100   * f_cpi_2005,     # crop losses and forest damage
  uc_zinc = 919000 * f_cpi_2005,     # soil quality
  # climate (SN 641 828, 28-30)
  ef_co2     = 209.1,                # g CO2-eq/vkm, passenger car (Tab. 7)
  co2_2010   = 40,                   # CHF/t CO2-eq in 2010 (2005 prices)
  co2_growth = 2.5,                  # +2.50 CHF/t per year
  # road categories for the unit costs
  highway_types     = c("motorway", "motorway_link", "trunk", "trunk_link"),
  in_town_speed_kmh = 60,            # non-highway links at <= 60 km/h count as in town / built-up
  intrazonal_km     = 0.5,           # template: intrazonal distance 500 m ...
  intrazonal_min    = 7,             # ... and intrazonal time 7 min
  # mode choice
  elasticity_form = "constant"       # "constant": D1 = D0 (x1/x0)^e ; "linear": D1 = D0 (1 + e (x1/x0 - 1))
)

# Projects (assignment, Part 3b). Costs in CHF.
projects <- list(
  tunnel  = list(name = "1: Tunnel Kuesnacht - Quaibruecke", build_years = 10, lifespan = 50,
                 construction = NA,    # computed from the tunnel length in 6a
                 annual_om = 0, renewal_interval = 20, renewal_share = 0.25),
  speed   = list(name = "2: Speed reduction City of Zurich", build_years = 2, lifespan = 5,
                 construction = 140e6, annual_om = 50e6),
  parking = list(name = "3: Parking pricing City of Zurich", build_years = 1, lifespan = 5,
                 construction = 2e6, annual_om = 0.2e6),
  ptfare  = list(name = "4: PT fare -50 %", build_years = 1, lifespan = 5,
                 construction = 0.5e6, annual_om = 150e6)
)

# Project-specific inputs
tunnel_from      <- "150996839"    # Romantik Seehotel Sonne, Kuesnacht
tunnel_to        <- "3017726323"   # Quaibruecke
tunnel_speed_kmh <- 80             # assumption
tunnel_cost_m    <- 65000          # CHF per metre and tube
tunnel_tubes     <- 2
tunnel_reserve   <- 0.40           # SN 641 820, 30.1, Tab. 3: tunnels without risk analysis
zurich_ids       <- 26101:26112    # City of Zurich (Kreise 1-12)
speed_factor     <- 1.30
parking_charge   <- 10             # CHF per car trip ending in the City of Zurich
pt_fare_factor   <- 0.5
pt_fare_rule     <- "both"         # "both": origin and destination in the area; "either": one end
# zones on Lake Zurich: BFS municipality numbers (= ID_Zo, 2010 boundaries) and names;
# the zones found are printed in 6d - check the list
lake_bfs <- c(133, 135, 137, 138, 139, 141, 142,           # Horgen, Kilchberg, Oberrieden, Richterswil,
                                                           # Rueschlikon, Thalwil, Waedenswil
              151, 152, 153, 154, 155, 156, 158, 159, 161) # Erlenbach, Herrliberg, Hombrechtikon, Kuesnacht,
                                                           # Maennedorf, Meilen, Staefa, Uetikon, Zollikon
lake_municipalities <- c("Kilchberg", "Rüschlikon", "Thalwil", "Oberrieden", "Horgen", "Wädenswil",
  "Richterswil", "Zollikon", "Küsnacht", "Erlenbach", "Herrliberg", "Meilen", "Uetikon am See",
  "Männedorf", "Stäfa", "Hombrechtikon", "Rapperswil-Jona", "Freienbach", "Wollerau")   # SZ/SG by name

run_traffic_sensitivity <- TRUE    # re-run the traffic model for the sensitivity analysis (7)


##### ----1) Load necessary data  #####
metro   <- read_sf(zone_dir, layer = "NPVM2010MetroZH")
demand  <- fread(od_file)
network <- readRDS(network_file)
dodgr_cache_off()   # the network is modified in section 6

network$from_id <- as.character(network$from_id)
network$to_id   <- as.character(network$to_id)
needed <- c("from_id", "to_id", "from_lon", "from_lat", "to_lon", "to_lat",
            "d", "d_weighted", "time", "time_weighted")
if (length(setdiff(needed, names(network))) > 0)
  stop("network.rds lacks: ", paste(setdiff(needed, names(network)), collapse = ", "))
if (!"highway" %in% names(network)) network$highway <- NA_character_
if (!"edge_id" %in% names(network)) network$edge_id <- seq_len(nrow(network))

# road category of every link for the unit costs, fixed on the reference network
# (so that the slower links of project 2 keep their category)
speed_kmh <- network$d / pmax(network$time, 1e-6) * 3.6
network$cba_cat <- case_when(network$highway %in% p$highway_types ~ "highway",
                             speed_kmh <= p$in_town_speed_kmh     ~ "in_town",
                             TRUE                                 ~ "out_town")
print(table(network$cba_cat))

# --- standardise the OD file to: from_zone, to_zone, MIV, OEV ---
zone_values <- function(col) as.character(st_drop_geometry(metro)[[col]])
is_zone_col <- function(x, ids) mean(as.character(x) %in% ids) > 0.9
# zone ID column of the shapefile that the OD file uses
candidates <- names(st_drop_geometry(metro))
overlap <- sapply(candidates, function(cl)
  max(sapply(demand, function(x) mean(as.character(x) %in% zone_values(cl)))))
if (overlap[zone_col] < 0.9) zone_col <- names(which.max(overlap))
if (max(overlap) < 0.9) stop("No zone ID of the shapefile matches the OD file; set col_from/col_to.")
ids <- zone_values(zone_col)
zone_cols <- names(demand)[sapply(demand, is_zone_col, ids = ids)]
if (is.null(col_from)) col_from <- zone_cols[1]
if (is.null(col_to))   col_to   <- zone_cols[2]
num_cols <- setdiff(names(demand)[sapply(demand, is.numeric)], c(col_from, col_to))
if (is.null(col_miv)) col_miv <- num_cols[grepl("miv|car|auto|pw|^iv", num_cols, ignore.case = TRUE)][1]
if (is.null(col_pt))  col_pt  <- num_cols[grepl("oev|öv|ov|pt|public", num_cols, ignore.case = TRUE) &
                                            num_cols != col_miv][1]
if (any(is.na(c(col_from, col_to, col_miv, col_pt))))
  stop("Could not detect the OD columns; set col_from, col_to, col_miv, col_pt in section 0.")
cat("OD file columns used: from =", col_from, "| to =", col_to, "| MIV =", col_miv,
    "| PT =", col_pt, "| zone ID =", zone_col, "\n")
demand <- demand %>%
  transmute(from_zone = as.character(.data[[col_from]]), to_zone = as.character(.data[[col_to]]),
            MIV = as.numeric(.data[[col_miv]]), OEV = as.numeric(.data[[col_pt]])) %>%
  group_by(from_zone, to_zone) %>% summarise(MIV = sum(MIV, na.rm = TRUE),
                                             OEV = sum(OEV, na.rm = TRUE), .groups = "drop")
cat(sprintf("Demand: %.0f MIV, %.0f PT per day\n", sum(demand$MIV), sum(demand$OEV)))

# elasticities from 2.3 (aggregate, 1 % increase)
el <- read_csv(elasticity_file, show_col_types = FALSE)
get_el <- function(attribute, response) {
  v <- el$elasticity[el$attribute == attribute & el$response_mode == response]
  if (length(v) != 1) stop("Elasticity ", attribute, " -> ", response, " not found")
  v
}
e <- list(car_tcar = get_el("totalTravelTime_car", "car"), pt_tcar = get_el("totalTravelTime_car", "pt"),
          car_ccar = get_el("cost_car", "car"),            pt_ccar = get_el("cost_car", "pt"),
          car_cpt  = get_el("cost_pt", "car"),             pt_cpt  = get_el("cost_pt", "pt"))
print(unlist(e))


##### ----2) Generate OD-Matrix with demand ####
### a) Assign to every NPVM-zone one node from the network
### Get nodes from dodgr network (largest connected component only)
if (!"component" %in% names(network)) network <- dodgr_components(network)
nodes_miv <- dodgr_vertices(network)
print(head(nodes_miv))
main_component <- as.integer(names(which.max(table(nodes_miv$component))))
nodes_miv <- nodes_miv[nodes_miv$component == main_component, ]

# make geodataframe of it
nodes_miv <- st_as_sf(nodes_miv, coords = c("x", "y"), crs = 4326)
nodes_miv <- st_transform(nodes_miv, crs = st_crs(metro))   # for join with zones
print(head(nodes_miv))

# Calculate geographical centroids from zones
npvm_centroids <- metro %>% st_centroid()

### Get one node per NPVM-Zone: nearest node of the main component
nearest <- st_nearest_feature(npvm_centroids, nodes_miv)
npvm_centroids$id <- as.character(nodes_miv$id[nearest])
npvm_centroids$dist_node_m <- as.numeric(st_distance(npvm_centroids, nodes_miv[nearest, ],
                                                     by_element = TRUE))
cat(sprintf("Centroid-to-node distance: median %.0f m, max %.0f m\n",
            median(npvm_centroids$dist_node_m), max(npvm_centroids$dist_node_m)))
if (anyDuplicated(npvm_centroids$id))
  warning(sum(duplicated(npvm_centroids$id)), " zones share a node; their mutual trips count as intrazonal.")

### b) Get OD-matrix (node to node) with demand
# Keep the info which NPVM zone each node belongs to
zones <- st_drop_geometry(npvm_centroids) %>%
  transmute(zone = as.character(.data[[zone_col]]), id,
            name = if ("N_Zo" %in% names(npvm_centroids)) N_Zo else NA_character_)
zone_nodes <- unique(zones$id)
city_zones <- as.character(st_drop_geometry(metro)[[zone_col]][metro$ID_Zo %in% zurich_ids])  # City of Zurich
stopifnot(length(city_zones) == 12)
OD <- expand_grid(from_zone = zones$zone, to_zone = zones$zone) %>%
  left_join(select(zones, from_zone = zone, from_id = id), by = "from_zone") %>%
  left_join(select(zones, to_zone = zone, to_id = id), by = "to_zone")

# join demand and sort
OD <- OD %>% left_join(demand, by = c("from_zone", "to_zone")) %>%
  mutate(MIV = replace_na(MIV, 0), OEV = replace_na(OEV, 0)) %>%
  arrange(from_zone, to_zone)
lost <- c(MIV = sum(demand$MIV) - sum(OD$MIV), OEV = sum(demand$OEV) - sum(OD$OEV))
if (any(abs(lost) > 1e-6)) warning("Demand outside the 143 zones dropped: ", paste(round(lost), collapse = " / "))

### c) Calculate Mode Shares (as given in the file: MIV and PT AADT)
OD$Total  <- OD$MIV + OD$OEV
OD$MIV_sh <- ifelse(OD$Total > 0, OD$MIV / OD$Total, NA)
OD$OEV_sh <- ifelse(OD$Total > 0, OD$OEV / OD$Total, NA)
occ_at <- function(y) approx(p$occ_years, p$occ_values, xout = y, rule = 2)$y
car_persons_factor <- if (miv_unit == "vehicles") 1 else 1 / occ_at(price_year)   # persons -> vehicles
if (miv_unit == "persons") OD$MIV <- OD$MIV * car_persons_factor   # demand in vehicles from here on
base_shares <- tibble(MIV = sum(OD$MIV), OEV = sum(OD$OEV),
                      MIV_share_file = sum(OD$MIV) / sum(OD$Total))
print(base_shares)


### 3) Travel time and distance ####
CalcTraveltime <- function(net, from, to, col_mode) {
  net$time <- net[[col_mode]]
  travel_times <- dodgr_times(graph = net, from = from, to = to)
  travel_times <- as.data.frame(as.table(travel_times), stringsAsFactors = FALSE)
  colnames(travel_times)[1:3] <- c("from_id", "to_id", col_mode)
  travel_times$from_id <- as.character(travel_times$from_id)
  travel_times$to_id   <- as.character(travel_times$to_id)
  travel_times
}

# fastest-path times (min) and distances along them (km) between all zone nodes
calc_od_times <- function(net) {
  tt <- CalcTraveltime(net, zone_nodes, zone_nodes, "time_weighted") %>%  # travel time
    left_join(CalcTraveltime(net, zone_nodes, zone_nodes, "d"),            # distance for costs
              by = c("from_id", "to_id")) %>%
    mutate(time_weighted = if_else(time_weighted == 0, p$intrazonal_min * 60, time_weighted),
           d = if_else(d == 0, p$intrazonal_km * 1000, d)) %>%   # intrazonal tt = 7 min; d = 500 m
    transmute(from_id, to_id, t_min = time_weighted / 60, d_km = d / 1000)
  if (any(!is.finite(tt$t_min))) stop(sum(!is.finite(tt$t_min)), " OD node pairs are unreachable")
  tt
}
Traveltimes <- calc_od_times(network)

### Costs
Traveltimes$cost_MIV <- Traveltimes$d_km * p$voc_per_km   # assumption: variable cost per km

### Add Demand
Dem_tt_basis <- OD %>% left_join(Traveltimes, by = c("from_id", "to_id")) %>%
  rename(t0 = t_min, d0 = d_km, c0 = cost_MIV)
cat(sprintf("Base: mean car time %.1f min, mean distance %.1f km (MIV-weighted)\n",
            weighted.mean(Dem_tt_basis$t0, Dem_tt_basis$MIV), weighted.mean(Dem_tt_basis$d0, Dem_tt_basis$MIV)))


### 4) Assignment ####
### Prepare OD_Matrix for dodgr: rows/columns in the order of zone_nodes
matrix4dodgr <- function(OD, col = "MIV") {
  m <- matrix(0, length(zone_nodes), length(zone_nodes), dimnames = list(zone_nodes, zone_nodes))
  agg <- OD %>% filter(from_id != to_id) %>% group_by(from_id, to_id) %>%
    summarise(v = sum(.data[[col]]), .groups = "drop")
  m[cbind(match(agg$from_id, zone_nodes), match(agg$to_id, zone_nodes))] <- agg$v
  m
}

# all-or-nothing assignment on the fastest paths
# norm_sums = FALSE: every edge of a path carries the full OD flow. dodgr's default
# (TRUE) divides each flow by the number of edges of its path, which makes the
# vehicle km far too small on a detailed network.
assign_car <- function(net, OD, col = "MIV") {
  net$d_weighted <- net$time_weighted     # set weights: route by travel time
  m <- matrix4dodgr(OD, col)
  if ("norm_sums" %in% names(formals(dodgr_flows_aggregate))) {
    dodgr_flows_aggregate(graph = net, from = zone_nodes, to = zone_nodes, flows = m,
                          norm_sums = FALSE, quiet = TRUE)
  } else {
    dodgr_flows_aggregate(graph = net, from = zone_nodes, to = zone_nodes, flows = m, quiet = TRUE)
  }
}

# get matrix and calculate flows, all or nothing
f_base <- assign_car(network, Dem_tt_basis, "MIV")
if (interactive()) dodgr_flowmap(f_base, linescale = 10)   # Plot

# edges as sf lines (undirected, flows of both directions added) for maps and export
edges_to_sf <- function(g, value = "flow") {
  g <- as.data.frame(g)
  g$key <- ifelse(g$from_id < g$to_id, paste(g$from_id, g$to_id), paste(g$to_id, g$from_id))
  g <- g %>% group_by(key) %>%
    summarise(from_lon = first(from_lon), from_lat = first(from_lat), to_lon = first(to_lon),
              to_lat = first(to_lat), highway = first(highway), value = sum(.data[[value]]),
              .groups = "drop") %>% filter(value != 0)
  geoms <- lapply(seq_len(nrow(g)), function(i)
    st_linestring(matrix(c(g$from_lon[i], g$from_lat[i], g$to_lon[i], g$to_lat[i]), 2, byrow = TRUE)))
  st_sf(select(g, key, highway, value), geometry = st_sfc(geoms, crs = 4326))
}
flows_base_sf <- edges_to_sf(f_base)
write_sf(flows_base_sf, file.path(out_dir, "flows_base.gpkg"), delete_dsn = TRUE)

plot_flows <- function(fl, title, file, diverging = FALSE) {
  fl <- st_transform(fl, st_crs(metro))
  g <- ggplot() + geom_sf(data = metro, fill = "grey97", colour = "grey80", linewidth = 0.2)
  if (diverging) {
    fl <- arrange(fl, abs(value))
    g <- g + geom_sf(data = fl, aes(colour = value, linewidth = abs(value))) +
      scale_colour_gradient2(low = "#2166ac", mid = "grey85", high = "#b2182b", name = "Change\n(veh/day)") +
      scale_linewidth(range = c(0.1, 2), guide = "none")
  } else {
    fl <- arrange(fl, value)
    g <- g + geom_sf(data = fl, aes(linewidth = value, colour = value)) +
      scale_colour_viridis_c(option = "magma", direction = -1, name = "Vehicles/day") +
      scale_linewidth(range = c(0.05, 2), guide = "none")
  }
  g <- g + labs(title = title) + theme_void()
  ggsave(file.path(out_dir, file), g, width = 8, height = 7, dpi = 300)
}
plot_flows(flows_base_sf, "Car flows, reference case (AADT)", "fig_flows_base.png")


### 5) Calculate Vehicle km ####
# by road category (column cba_cat, section 1): highway, in town, out of town, tunnel
categories <- c("highway", "in_town", "out_town", "tunnel")
calc_vkm <- function(f, OD, col = "MIV", dcol = "d0") {
  net_vkm <- tapply(f$flow * f$d / 1000, factor(f$cba_cat, levels = categories), sum)
  net_vkm[is.na(net_vkm)] <- 0
  intra <- OD$from_id == OD$to_id                     # intrazonal trips: 0.5 km in town
  net_vkm["in_town"] <- net_vkm["in_town"] + sum(OD[[col]][intra] * OD[[dcol]][intra])
  net_vkm
}
vkm_base <- calc_vkm(f_base, Dem_tt_basis, "MIV", "d0")
print(round(vkm_base))
# check: vkm assigned to the network = OD demand x distance of the fastest path
inter   <- Dem_tt_basis$from_id != Dem_tt_basis$to_id
vkm_od  <- sum(Dem_tt_basis$MIV[inter] * Dem_tt_basis$d0[inter])
vkm_net <- sum(f_base$flow * f_base$d / 1000)
cat(sprintf("Check: network vkm %.0f vs OD x distance %.0f (ratio %.3f)\n", vkm_net, vkm_od, vkm_net / vkm_od))
if (abs(vkm_net / vkm_od - 1) > 0.02) stop("Assigned vkm differ from OD demand x distance: check the assignment")
cat(sprintf("Base: %.2f Mio vkm per day\n", sum(vkm_base) / 1e6))
write_csv(tibble(category = categories, vkm_per_day = as.numeric(vkm_base)),
          file.path(out_dir, "base_vkm_by_category.csv"))


##### ----6) Assessment of project impacts  #####
### Helper functions used for all projects

# pivot point: new demand relative to the base, from the 2.3 elasticities
pivot_factor <- function(x0, x1, elasticity, form = p$elasticity_form) {
  r <- x1 / x0
  r[!is.finite(r)] <- 1
  if (form == "constant") r^elasticity else pmax(0, 1 + elasticity * (r - 1))
}

# steps 2-4 for one scenario
run_scenario <- function(net, park_add = 0, pt_cost_factor = 1, form = p$elasticity_form,
                         new_times = TRUE) {
  # 2) new travel times and costs
  tt <- if (new_times) calc_od_times(net) else Traveltimes %>% select(from_id, to_id, t_min, d_km)
  od <- Dem_tt_basis %>%
    left_join(rename(tt, t1 = t_min, d1 = d_km), by = c("from_id", "to_id")) %>%
    mutate(park = park_add, pt_factor = pt_cost_factor,
           c1 = d1 * p$voc_per_km + park)
  # 3) mode share impacts with the pivot point approach
  od <- od %>% mutate(
    f_car = pivot_factor(t0, t1, e$car_tcar, form) * pivot_factor(c0, c1, e$car_ccar, form) *
            pivot_factor(1, pt_factor, e$car_cpt, form),
    f_pt  = pivot_factor(t0, t1, e$pt_tcar, form) * pivot_factor(c0, c1, e$pt_ccar, form) *
            pivot_factor(1, pt_factor, e$pt_cpt, form),
    MIV1 = MIV * f_car, OEV1 = OEV * f_pt)
  # 4) assignment and vehicle km
  f <- assign_car(net, od, "MIV1")
  list(od = od, flows = f, vkm = calc_vkm(f, od, "MIV1", "d1"))
}

# daily impacts relative to the reference case (quantities for the CBA)
impacts <- function(sc) {
  od <- sc$od
  F0 <- od$MIV; F1 <- od$MIV1; Fmin <- pmin(F0, F1); dF <- abs(F1 - F0)
  dt_h <- (od$t0 - od$t1) / 60                       # time saved per vehicle trip (h)
  dBK  <- od$c0 - od$c1                              # saved operating cost + charges per trip (CHF)
  list(
    veh_h_existing  = sum(Fmin * dt_h),              # SN 641 820, 35 (before occupancy)
    veh_h_induced   = 0.5 * sum(dF * dt_h),          # SN 641 820, 36, time part
    bk_induced      = 0.5 * sum(dF * dBK),           # SN 641 820, 36, cost part (CHF)
    voc_existing    = sum(Fmin * (od$d0 - od$d1)) * p$voc_per_km,   # SN 641 820, 37 (CHF)
    charges_paid    = sum(Fmin * od$park),           # parking charges of the remaining trips (transfer)
    dvkm            = sc$vkm - vkm_base,             # by road category
    dMIV = sum(F1) - sum(F0), dOEV = sum(od$OEV1) - sum(od$OEV),
    dveh_h_total = sum(F1 * od$t1 - F0 * od$t0) / 60)
}

# step 5: CBA for one project (annual flows, discounting, NPV, BCR)
run_cba <- function(proj, imp, p, reserve = tunnel_reserve) {
  years    <- p$start_year + seq_len(proj$build_years + proj$lifespan) - 1
  op_years <- tail(years, proj$lifespan)
  op_idx   <- seq_along(op_years)
  flows    <- list()
  add <- function(indicator, group, year, value)
    flows[[length(flows) + 1]] <<- tibble(indicator, group, year, value)

  # investment and operation
  construction <- if (is.na(proj$construction)) proj$construction_base * (1 + reserve) else proj$construction
  add("Construction costs", "Costs", head(years, proj$build_years), -construction / proj$build_years)
  if (proj$annual_om > 0) add("Operation and maintenance", "Costs", op_years, -proj$annual_om)
  if (!is.null(proj$renewal_interval)) {
    ren_idx <- seq(proj$renewal_interval, proj$lifespan - 1, by = proj$renewal_interval)
    renewal <- proj$renewal_share * construction
    add("Renewal of equipment", "Costs", op_years[ren_idx], -renewal)
    # residual value of the last renewal (linear depreciation, SN 641 820, 30.3)
    remaining <- (max(ren_idx) + proj$renewal_interval - proj$lifespan) / proj$renewal_interval
    if (remaining > 0) add("Residual value", "Costs", max(op_years), renewal * remaining)
  }

  # traffic and external effects in the operating years
  y   <- op_years
  ann <- p$days_per_year
  occ <- occ_at(y)
  vtt <- p$vtt * (1 + p$vtt_growth)^(y - price_year)
  add("Travel time savings", "Users", y, imp$veh_h_existing * occ * vtt * ann)
  add("Net benefit of induced traffic", "Users", y,
      (imp$veh_h_induced * occ * vtt + imp$bk_induced) * ann)
  add("Vehicle operating costs", "Users", y, imp$voc_existing * ann)
  if (imp$charges_paid > 0) {
    add("Parking charges (users)", "Transfers", y, -imp$charges_paid * ann)
    add("Parking revenues (state)", "Transfers", y, imp$charges_paid * ann)
  }
  dv <- imp$dvkm
  acc_cost <- dv["highway"] * p$acc_rate["highway"] + dv["tunnel"] * p$acc_rate["highway"] +
              dv["in_town"] * p$acc_rate["in_town"] + dv["out_town"] * p$acc_rate["out_town"]
  add("Accidents", "External", y, -acc_cost * (1 + p$acc_trend)^(y - 2005) * ann)
  noise_vkm <- dv["highway"] + dv["in_town"] + dv["out_town"]           # no noise in the tunnel
  add("Noise", "External", y, -noise_vkm * p$noise_rate * (1 + p$noise_trend)^(y - 2005) * ann)
  built <- dv["in_town"]; undev <- dv["highway"] + dv["out_town"] + dv["tunnel"]
  pm10_t <- p$ef_pm10 * 1e-6                                            # t per vkm
  health <- pm10_t * (built * (p$uc_pm10_health["built"] + p$uc_pm10_health["regional"]) +
                      undev * (p$uc_pm10_health["undeveloped"] + p$uc_pm10_health["regional"]))
  other_air <- pm10_t * (built * (p$uc_pm10_build["built"] + p$uc_pm10_build["regional"]) +
                         undev * (p$uc_pm10_build["undeveloped"] + p$uc_pm10_build["regional"])) +
               sum(dv) * (p$ef_nox * 1e-6 * p$uc_nox + p$ef_zinc * 1e-6 * p$uc_zinc)
  add("Air pollution: health", "External", y, -health * ann)
  add("Air pollution: buildings, vegetation, soil", "External", y, -other_air * ann)
  co2_price <- (p$co2_2010 + p$co2_growth * (y - 2010)) * f_cpi_2005
  add("Climate", "External", y, -sum(dv) * p$ef_co2 * 1e-6 * co2_price * ann)

  annual <- bind_rows(flows) %>%
    mutate(value = unname(value), discount = (1 + p$discount_rate)^-(year - p$ref_year),
           pv = value * discount)
  pv <- annual %>% group_by(group, indicator) %>% summarise(pv = sum(pv), .groups = "drop")
  pv_costs    <- -sum(pv$pv[pv$group == "Costs"])
  pv_benefits <-  sum(pv$pv[pv$group != "Costs"])
  list(annual = annual, pv = pv, construction = construction,
       summary = tibble(project = proj$name, pv_costs = pv_costs, pv_benefits = pv_benefits,
                        npv = pv_benefits - pv_costs, bcr = pv_benefits / pv_costs))
}

# map of flow changes
plot_change <- function(sc, title, file) {
  g <- sc$flows
  g$dflow <- g$flow - f_base$flow[match(g$edge_id, f_base$edge_id)]
  g$dflow[is.na(g$dflow)] <- g$flow[is.na(g$dflow)]   # new edges (tunnel)
  fl <- edges_to_sf(g, "dflow") %>% filter(abs(value) > 1)
  plot_flows(fl, title, file, diverging = TRUE)
  write_sf(fl, file.path(out_dir, sub(".png", ".gpkg", file)), delete_dsn = TRUE)
}

scen <- list(); imp <- list(); cba <- list()


##### ----6a) Tunnel  #####
# 1) Insert link: two directed edges between the two nodes (one per tube)
add_tunnel <- function(net, speed_kmh = tunnel_speed_kmh) {
  v <- dodgr_vertices(net)
  a <- v[v$id == tunnel_from, ]; b <- v[v$id == tunnel_to, ]
  if (nrow(a) != 1 || nrow(b) != 1) stop("Tunnel nodes not found in the network")
  len_m <- as.numeric(st_distance(st_sfc(st_point(c(a$x, a$y)), crs = 4326),
                                  st_sfc(st_point(c(b$x, b$y)), crs = 4326)))
  new <- net[c(1, 1), ]
  new$from_id  <- c(tunnel_from, tunnel_to); new$to_id  <- c(tunnel_to, tunnel_from)
  new$from_lon <- c(a$x, b$x); new$from_lat <- c(a$y, b$y)
  new$to_lon   <- c(b$x, a$x); new$to_lat   <- c(b$y, a$y)
  new$d <- new$d_weighted <- len_m
  new$time <- new$time_weighted <- len_m / (speed_kmh / 3.6)
  new$highway <- "tunnel"
  new$cba_cat <- "tunnel"
  if ("component" %in% names(new)) new$component <- net$component[net$from_id == tunnel_from][1]
  new$edge_id <- if (is.numeric(net$edge_id)) max(net$edge_id) + 1:2 else paste0("tunnel_", 1:2)
  if ("way_id" %in% names(new)) new$way_id <- "tunnel"
  out <- rbind(net, new)
  attr(out, "length_m") <- len_m
  out
}
net_tunnel <- add_tunnel(network)
tunnel_length <- attr(net_tunnel, "length_m")
projects$tunnel$construction_base <- tunnel_cost_m * tunnel_length * tunnel_tubes
cat(sprintf("Tunnel: %.0f m, %.0f km/h, construction %.0f MCHF (incl. %d %% reserve)\n",
            tunnel_length, tunnel_speed_kmh,
            projects$tunnel$construction_base * (1 + tunnel_reserve) / 1e6, round(100 * tunnel_reserve)))
# 2) Calculate new travel times  3) mode share impacts  4) assignment and vkm
scen$tunnel <- run_scenario(net_tunnel)
imp$tunnel  <- impacts(scen$tunnel)
plot_change(scen$tunnel, "Change in car flows: tunnel", "fig_flow_change_tunnel.png")
# 5) CBA
cba$tunnel <- run_cba(projects$tunnel, imp$tunnel, p)


##### ----6b) Speed reduction  #####
# 1) Select affected links (spatial intersection of the link midpoints with the city zones)
city <- st_union(metro[as.character(metro$ID_Zo) %in% as.character(zurich_ids), ])
mid  <- st_as_sf(data.frame(x = (network$from_lon + network$to_lon) / 2,
                            y = (network$from_lat + network$to_lat) / 2),
                 coords = c("x", "y"), crs = 4326) %>% st_transform(st_crs(metro))
in_city <- lengths(st_intersects(mid, city)) > 0
cat(sprintf("Speed reduction: %d of %d links in the City of Zurich\n", sum(in_city), length(in_city)))
net_speed <- network
net_speed$time[in_city]          <- net_speed$time[in_city] * speed_factor
net_speed$time_weighted[in_city] <- net_speed$time_weighted[in_city] * speed_factor
# 2) new travel times  3) mode share impacts  4) assignment and vkm
scen$speed <- run_scenario(net_speed)
imp$speed  <- impacts(scen$speed)
plot_change(scen$speed, "Change in car flows: speed reduction", "fig_flow_change_speed.png")
# 5) CBA
cba$speed <- run_cba(projects$speed, imp$speed, p)


##### ----6c) Parking-Pricing  #####
# 1) add 10 CHF to all trips ending in the City of Zurich (% cost change in the pivot point)
park_add <- ifelse(Dem_tt_basis$to_zone %in% city_zones, parking_charge, 0)
# 2) mode share impacts  3) assignment and vkm (travel times unchanged)
scen$parking <- run_scenario(network, park_add = park_add, new_times = FALSE)
imp$parking  <- impacts(scen$parking)
plot_change(scen$parking, "Change in car flows: parking pricing", "fig_flow_change_parking.png")
# 5) CBA
cba$parking <- run_cba(projects$parking, imp$parking, p)


##### ----6d) PT Fare decrease  #####
# 1) Mark the zones: City of Zurich and the zones bordering Lake Zurich
norm_name <- function(x) {
  x <- sub("\\s*\\(.*\\)$", "", x)                                    # "Küsnacht (ZH)" -> "Küsnacht"
  x <- gsub("ä", "ae", gsub("ö", "oe", gsub("ü", "ue", tolower(x))))  # Küsnacht = Kuesnacht
  trimws(x)
}
lake_by_id <- as.character(st_drop_geometry(metro)[[zone_col]][metro$ID_Zo %in% lake_bfs])
lake_zones <- union(lake_by_id, zones$zone[norm_name(zones$name) %in% norm_name(lake_municipalities)])
cat("Lake zones found (", length(lake_zones), "):",
    paste(sort(zones$name[zones$zone %in% lake_zones]), collapse = ", "), "\n")
fare_zones <- union(city_zones, lake_zones)
o_in <- Dem_tt_basis$from_zone %in% fare_zones; d_in <- Dem_tt_basis$to_zone %in% fare_zones
affected <- if (pt_fare_rule == "both") o_in & d_in else o_in | d_in
pt_factor <- ifelse(affected, pt_fare_factor, 1)
# 2) mode share impacts  3) assignment and vkm
scen$ptfare <- run_scenario(network, pt_cost_factor = pt_factor, new_times = FALSE)
imp$ptfare  <- impacts(scen$ptfare)
plot_change(scen$ptfare, "Change in car flows: PT fare reduction", "fig_flow_change_ptfare.png")
# 5) CBA
cba$ptfare <- run_cba(projects$ptfare, imp$ptfare, p)


##### ----7) Comparison of the projects and sensitivity analysis  #####
### Traffic impacts per day
impact_table <- bind_rows(lapply(names(imp), function(k) {
  x <- imp[[k]]
  tibble(project = projects[[k]]$name, dMIV_trips = x$dMIV, dOEV_trips = x$dOEV,
         dMIV_pct = 100 * x$dMIV / sum(Dem_tt_basis$MIV), dOEV_pct = 100 * x$dOEV / sum(Dem_tt_basis$OEV),
         veh_h_saved_existing = x$veh_h_existing, dveh_h_total = x$dveh_h_total,
         dvkm_highway = x$dvkm["highway"], dvkm_in_town = x$dvkm["in_town"],
         dvkm_out_town = x$dvkm["out_town"], dvkm_tunnel = x$dvkm["tunnel"],
         dvkm_total = sum(x$dvkm), dvkm_pct = 100 * sum(x$dvkm) / sum(vkm_base))
}))
print(impact_table, width = Inf)
write_csv(impact_table, file.path(out_dir, "traffic_impacts_per_day.csv"))

### CBA results
pv_table <- bind_rows(lapply(names(cba), function(k) mutate(cba[[k]]$pv, project = projects[[k]]$name))) %>%
  mutate(pv_MCHF = pv / 1e6) %>% select(project, group, indicator, pv_MCHF)
summary_table <- bind_rows(lapply(cba, `[[`, "summary")) %>%
  mutate(across(c(pv_costs, pv_benefits, npv), ~ .x / 1e6, .names = "{.col}_MCHF")) %>%
  select(project, pv_costs_MCHF, pv_benefits_MCHF, npv_MCHF, bcr)
print(pv_table %>% pivot_wider(names_from = project, values_from = pv_MCHF), width = Inf)
print(summary_table, width = Inf)
write_csv(pv_table, file.path(out_dir, "cba_present_values_by_indicator.csv"))
write_csv(summary_table, file.path(out_dir, "cba_summary.csv"))
write_csv(bind_rows(lapply(names(cba), function(k) mutate(cba[[k]]$annual, project = projects[[k]]$name))),
          file.path(out_dir, "cba_annual_flows.csv"))

indicator_order <- c("Construction costs", "Operation and maintenance", "Renewal of equipment",
                     "Residual value", "Travel time savings", "Net benefit of induced traffic",
                     "Vehicle operating costs", "Parking charges (users)", "Parking revenues (state)",
                     "Accidents", "Noise", "Air pollution: health",
                     "Air pollution: buildings, vegetation, soil", "Climate")
fig_pv <- ggplot(pv_table %>% filter(abs(pv_MCHF) > 1e-9) %>%
                   mutate(indicator = factor(indicator, levels = rev(indicator_order))),
                 aes(x = pv_MCHF, y = indicator, fill = group)) +
  geom_col() + geom_vline(xintercept = 0, linewidth = 0.3) +
  facet_wrap(~ project, scales = "free", ncol = 2) +
  labs(x = "Present value (MCHF)", y = NULL, fill = NULL) + theme_minimal(base_size = 9) +
  theme(legend.position = "bottom")
ggsave(file.path(out_dir, "fig_cba_present_values.png"), fig_pv, width = 10, height = 7, dpi = 300)

### Sensitivity analysis (SN 641 820, 10.6)
# a) monetary parameters: re-evaluate the stored traffic impacts
sens_cases <- list(
  "Base case"                     = list(),
  "Discount rate 3 %"             = list(discount_rate = 0.03),        # SN 641 821
  "VTT -25 %"                     = list(vtt = p$vtt * 0.75),          # SN 641 822a, 11
  "VTT +25 %"                     = list(vtt = p$vtt * 1.25),
  "No decline of accident costs"  = list(acc_trend = 0),               # SN 641 824, 19
  "VTT real growth 1 % p.a."      = list(vtt_growth = 0.01))
sens <- bind_rows(lapply(names(sens_cases), function(case) {
  p_s <- modifyList(p, sens_cases[[case]])
  bind_rows(lapply(names(cba), function(k) run_cba(projects[[k]], imp[[k]], p_s)$summary)) %>%
    mutate(case = case)
}))
sens <- bind_rows(sens, run_cba(projects$tunnel, imp$tunnel, p, reserve = 0)$summary %>%
                    mutate(case = "Tunnel without 40 % reserve"))
# b) traffic model: other pivot-point form and lower tunnel speed (re-runs assignment)
if (run_traffic_sensitivity) {
  lin <- list(tunnel  = run_scenario(net_tunnel, form = "linear"),
              speed   = run_scenario(net_speed, form = "linear"),
              parking = run_scenario(network, park_add = park_add, form = "linear", new_times = FALSE),
              ptfare  = run_scenario(network, pt_cost_factor = pt_factor, form = "linear", new_times = FALSE))
  sens <- bind_rows(sens, bind_rows(lapply(names(lin), function(k)
    run_cba(projects[[k]], impacts(lin[[k]]), p)$summary)) %>% mutate(case = "Linear pivot point"))
  slow <- run_scenario(add_tunnel(network, speed_kmh = 60))
  sens <- bind_rows(sens, run_cba(projects$tunnel, impacts(slow), p)$summary %>%
                      mutate(case = "Tunnel speed 60 km/h"))
}
sens_table <- sens %>% mutate(npv_MCHF = npv / 1e6) %>%
  select(case, project, npv_MCHF, bcr) %>% arrange(project, case)
print(sens_table, n = Inf)
write_csv(sens_table, file.path(out_dir, "cba_sensitivity.csv"))

cat("\nAll outputs written to", out_dir, "\n")
