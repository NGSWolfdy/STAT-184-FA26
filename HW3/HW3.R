# STAT 184 - Homework 3
# Andrew Whalen

# Install packages once in the Console if needed:
# install.packages(c("ggplot2", "dplyr", "tidyr", "readr", "sf"))

library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(sf)

vehicles <- ggplot2::mpg        # Full dataset
gems     <- ggplot2::diamonds   # Full dataset


# Problem 1

# Part A

p_A <- ggplot(vehicles, aes(x = displ, y = hwy)) +
  geom_point(aes(colour = drv)) +
  geom_smooth(method = "lm", se = FALSE, colour = "blue") +
  facet_wrap(~ drv) +
  labs(x = "Engine displacement (litres)",
       y = "Highway fuel economy (mpg)",
       colour = "drv") +
  theme_bw()

p_A

# ANSWER:
#
# The three lines come from the faceting, not from the colour mapping. facet_wrap(~ drv) splits the 234 cars into three separate panels, and every layer is recomputed inside each panel on only that panel's rows, so geom_smooth() fits one regression per drive type.
#
# The colour aesthetic cannot be responsible, because it is set inside geom_point() rather than in the global ggplot() call. An aesthetic declared in one layer applies only to that layer, so the smooth layer never sees drv and has no grouping of its own.
#
# The giveaway is that all three lines are the same blue. If drv were mapped globally, the smooth layer would inherit it, split the data by group, and draw three lines in the three drv colours instead.


# Part B

p_B_count <- ggplot(vehicles, aes(x = drv, fill = factor(cyl))) +
  geom_bar() +
  labs(x = "drv", y = "count", fill = "factor(cyl)") +
  theme_bw()

p_B_prop <- ggplot(vehicles, aes(x = drv, fill = factor(cyl))) +
  geom_bar(position = "fill") +
  labs(x = "drv", y = "Proportion within drive type", fill = "factor(cyl)") +
  theme_bw()

p_B_count
p_B_prop

count(vehicles, drv)   # the actual group sizes behind the two plots

# ANSWER:
#
# position = "fill" rescales every bar to a total height of 1, so the equal heights in the right plot are built in by the geometry and carry no information about sample size at all. Each bar answers "what share of THIS drive type has each cylinder count", and shares always sum to 1.
#
# The counts underneath are nowhere near equal: 103 four-wheel-drive cars, 106 front-wheel-drive, and only 25 rear-wheel-drive. That is visible in the left plot, where bar height is the actual count, and erased in the right one.
#
# This matters for reading the r bar. It looks as substantial as the others, but it rests on 25 cars, so its proportions are far noisier than the proportions for 4 and f - a single reclassified car moves it by 4 percentage points.


# Part C

# The smaller table: drop the handful of very large stones so the 0.01-carat
# bins are legible on a fixed 0 to 3 carat axis. Both histograms use this table.
gems_small <- gems %>% filter(carat <= 3)

n_retained <- nrow(gems_small)
n_excluded <- nrow(gems) - n_retained

n_retained   # 53908
n_excluded   # 32

carat_range <- c(0, 3)

p_fine <- ggplot(gems_small, aes(x = carat)) +
  geom_histogram(binwidth = 0.01, boundary = 0, closed = "right") +
  scale_x_continuous(limits = carat_range, breaks = seq(0, 3, 0.5)) +
  labs(title = "Carat, bin width = 0.01", x = "carat", y = "count") +
  theme_bw()

p_coarse <- ggplot(gems_small, aes(x = carat)) +
  geom_histogram(binwidth = 0.5, boundary = 0, closed = "right") +
  scale_x_continuous(limits = carat_range, breaks = seq(0, 3, 0.5)) +
  labs(title = "Carat, bin width = 0.5", x = "carat", y = "count") +
  theme_bw()

p_fine
p_coarse

# counts at exactly 0.99 and exactly 1.00 carat, from the ORIGINAL gems
gems %>% filter(carat %in% c(0.99, 1.00)) %>% count(carat)

# ANSWER:
#
# The narrow bins reveal that carat is not smoothly distributed: it piles up on round values. There are tall spikes at 0.30, 0.40, 0.50, 0.70, 0.90, 1.00, 1.50 and 2.00, with visible gaps in the bins just below each one.
#
# The sharpest case is 1 carat, where 1558 diamonds are recorded at exactly 1.00 against only 23 at 0.99 - a 68-fold jump across one hundredth of a carat.
#
# That is a pricing and cutting artifact rather than a fact about rough stones. A stone that would come in just under a round threshold is worth noticeably more at the threshold, so cutters stop there and graders round up to it.
#
# The 0.5 bin width destroys all of this. Each wide bin swallows several spikes and the gaps between them, leaving a smooth decreasing shape that looks like an ordinary skewed distribution.


# Problems 2 and 3
# Study area: Chicago, IL | Facilities: public library branches | Areas: community areas

POINTS_FILE   <- "data/x8fc-8rcq.csv"                  # CPL branches (Socrata CSV export)
BOUNDARY_FILE <- "data/chicago_community_areas.geojson" # Community areas (GeoJSON)

data_sources <- tibble::tibble(
  dataset     = c("Facility points", "Area boundaries"),
  description = c("Libraries - Locations, Contact Information, and Usual Hours of Operation",
                  "Boundaries - Community Areas"),
  publisher   = c("City of Chicago Data Portal (Chicago Public Library)",
                  "City of Chicago Data Portal"),
  dataset_id  = c("x8fc-8rcq", "igwz-8jzy"),
  url         = c("https://data.cityofchicago.org/Education/Libraries-Locations-Contact-Information-and-Usual-/x8fc-8rcq",
                  "https://data.cityofchicago.org/Facilities-Geographic-Boundaries/Boundaries-Community-Areas/igwz-8jzy"),
  format      = c("CSV", "GeoJSON"),
  license     = c("See City of Chicago Data Portal Terms of Use",
                  "See City of Chicago Data Portal Terms of Use"),
  downloaded  = c("2026-11-08", "2026-11-08"),
  file        = c(POINTS_FILE, BOUNDARY_FILE)
)
write_csv(data_sources, "data_sources.csv")
data_sources


# Problem 2

# Read the raw point data

raw_points <- read_csv(POINTS_FILE, show_col_types = FALSE)
n_raw <- nrow(raw_points)
n_raw            # 82

names(raw_points)

# The Socrata export stores coordinates inside a single `location` field that
# ends with "(latitude, longitude)", so they have to be pulled out with a
# regular expression before anything spatial can happen.
raw_points$location[1]

# The field spans several lines, so the newlines are flattened to spaces
# before the "(latitude, longitude)" pair is pulled out of the end of it.
work <- raw_points %>%
  mutate(loc_flat = gsub("[\r\n]+", " ", location)) %>%
  transmute(
    site_name = as.character(branch_),
    address   = as.character(address),
    zip       = as.character(zip),
    lat = as.numeric(sub(".*\\(\\s*(-?[0-9.]+)\\s*,\\s*(-?[0-9.]+)\\s*\\).*", "\\1",
                         loc_flat, perl = TRUE)),
    lon = as.numeric(sub(".*\\(\\s*(-?[0-9.]+)\\s*,\\s*(-?[0-9.]+)\\s*\\).*", "\\2",
                         loc_flat, perl = TRUE))
  ) %>%
  mutate(
    site_id = paste0("CPL", sprintf("%03d", row_number())),   # unique facility ID
    drop_reason = case_when(
      is.na(lat) | is.na(lon)                      ~ "missing or unparseable coordinate",
      abs(lat) > 90 | abs(lon) > 180               ~ "coordinate out of valid range",
      lat == 0 & lon == 0                          ~ "null island (0,0)",
      TRUE                                         ~ NA_character_
    )
  ) %>%
  select(site_id, site_name, address, zip, lon, lat, drop_reason)

# Report coordinate problems and removals

removal_report <- work %>%
  filter(!is.na(drop_reason)) %>%
  count(drop_reason, name = "n_removed")
removal_report

removed_rows <- work %>% filter(!is.na(drop_reason)) %>% select(site_id, site_name, lon, lat)
removed_rows

clean <- work %>% filter(is.na(drop_reason)) %>% select(-drop_reason)

# Duplicate IDs are repaired rather than deleted; a repeated label does not
# make the facility behind it any less real.
dup_ids   <- sum(duplicated(clean$site_id))
dup_names <- sum(duplicated(clean$site_name))
clean <- clean %>% mutate(site_id = make.unique(site_id, sep = "_"))

# Facilities that SHARE COORDINATES are deliberately KEPT, as instructed.
# They are counted and reported, not removed.
shared_coords <- clean %>% count(lon, lat) %>% filter(n > 1) %>% nrow()

n_clean <- nrow(clean)

cat("records before cleaning:", n_raw,
    "| after cleaning:", n_clean,
    "| removed:", n_raw - n_clean,
    "| duplicate IDs:", dup_ids,
    "| duplicate branch names:", dup_names,
    "| coordinate pairs shared by >1 site:", shared_coords, "\n")

stopifnot(n_clean >= 20)   # assignment requires at least 20 usable facilities

# Project to a metre-based CRS

sites_ll <- st_as_sf(clean, coords = c("lon", "lat"), crs = 4326)

# Choose the UTM zone containing the data so distances are in metres and
# accurate for this study area. Chicago falls in UTM zone 16 North.
ctr      <- st_coordinates(st_centroid(st_union(sites_ll)))
utm_zone <- floor((ctr[1] + 180) / 6) + 1
utm_epsg <- if (ctr[2] >= 0) 32600 + utm_zone else 32700 + utm_zone

sites_m <- st_transform(sites_ll, utm_epsg)

st_crs(sites_m)$input
cat("projected CRS: EPSG:", utm_epsg,
    " (UTM zone ", utm_zone, "N) | units: ", st_crs(sites_m)$units, "\n", sep = "")

# Map 1: retained facilities

# Captions are wrapped and left-aligned so the full source/date text stays
# inside the figure instead of being clipped at the edges.
wrap_cap <- function(x, width = 78) paste(strwrap(x, width = width), collapse = "\n")
cap_theme <- theme(plot.caption = element_text(hjust = 0, size = 7, colour = "grey25"))

cap <- wrap_cap(paste0("Source: ", data_sources$publisher[1], " (", data_sources$dataset_id[1],
              "). Downloaded ", data_sources$downloaded[1],
              ". CRS: EPSG:", utm_epsg, " (metres)."))

p_sites <- ggplot() +
  geom_sf(data = sites_m, colour = "#1f6feb", size = 1.9, alpha = 0.85) +
  labs(title    = "Chicago Public Library branches",
       subtitle = paste(nrow(sites_m), "retained branches"),
       caption  = cap) +
  theme_bw() + cap_theme

p_sites

# Buffers
# st_union() dissolves the overlapping discs before the area is measured.

buf_500  <- st_union(st_buffer(sites_m,  500))
buf_1000 <- st_union(st_buffer(sites_m, 1000))

buffer_summary <- tibble::tibble(
  radius_m       = c(500, 1000),
  union_area_km2 = c(as.numeric(st_area(buf_500))  / 1e6,
                     as.numeric(st_area(buf_1000)) / 1e6)
)
buffer_summary

# the 1,000 m area must be at least as large as the 500 m area
stopifnot(buffer_summary$union_area_km2[2] >= buffer_summary$union_area_km2[1])

# how much double counting st_union() removed
naive_500  <- sum(as.numeric(st_area(st_buffer(sites_m,  500)))) / 1e6
naive_1000 <- sum(as.numeric(st_area(st_buffer(sites_m, 1000)))) / 1e6
cat(" 500 m: union", round(buffer_summary$union_area_km2[1], 3),
    "km2 vs naive sum", round(naive_500, 3),
    "-> overlap removed", round(naive_500 - buffer_summary$union_area_km2[1], 3), "km2\n")
cat("1000 m: union", round(buffer_summary$union_area_km2[2], 3),
    "km2 vs naive sum", round(naive_1000, 3),
    "-> overlap removed", round(naive_1000 - buffer_summary$union_area_km2[2], 3), "km2\n")

# Map 2: facilities with combined 500 m buffer

p_buffers <- ggplot() +
  geom_sf(data = st_sf(geometry = buf_500),
          aes(fill = "Within 500 m of a branch"), colour = NA, alpha = 0.45) +
  geom_sf(data = sites_m, aes(colour = "Library branch"), size = 1.6) +
  scale_fill_manual(name = NULL, values = c("Within 500 m of a branch" = "#1f6feb")) +
  scale_colour_manual(name = NULL, values = c("Library branch" = "black")) +
  labs(title    = "Area within 500 m of a Chicago Public Library branch",
       subtitle = paste0("Combined (dissolved) buffer area: ",
                         round(buffer_summary$union_area_km2[1], 2), " km2"),
       caption  = cap) +
  theme_bw() + cap_theme

p_buffers

# ANSWER:
#
# st_union() is what makes the area honest. Buffering 80-odd branches at 500 m produces discs that overlap wherever branches are close together, and simply adding their areas counts the shared ground once per branch - the comparison printed above shows exactly how much that inflates the total. Dissolving them first counts every square metre once.
#
# The buffers are not clipped to the city boundary, so coverage that spills past the city limits is included, as instructed.
#
# The 1,000 m union is necessarily at least as large as the 500 m union, because any point within 500 m of a branch is also within 1,000 m of that same branch; the check above asserts this rather than assuming it. It is not four times as large, though: at 1,000 m the discs overlap far more, so the dissolved area grows much more slowly than the squared radius alone would suggest.


# Problem 3

bnd_raw   <- st_read(BOUNDARY_FILE, quiet = TRUE)
n_bnd_raw <- nrow(bnd_raw)

districts <- bnd_raw %>%
  transmute(district_id   = as.character(area_numbe),
            district_name = as.character(community))

# Boundary checks

bnd_missing_id <- sum(is.na(districts$district_id))
bnd_dup_id     <- sum(duplicated(districts$district_id))
bnd_empty      <- sum(st_is_empty(districts))
bnd_invalid    <- sum(!st_is_valid(districts))

cat("boundaries:", n_bnd_raw,
    "| missing IDs:", bnd_missing_id,
    "| duplicate IDs:", bnd_dup_id,
    "| empty shapes:", bnd_empty,
    "| invalid shapes:", bnd_invalid, "\n")

# repair invalid rings, drop anything still empty, keep IDs unique
districts <- districts %>%
  st_make_valid() %>%
  filter(!st_is_empty(.)) %>%
  mutate(district_id = make.unique(district_id, sep = "_"))

bnd_repaired <- bnd_invalid
bnd_dropped  <- n_bnd_raw - nrow(districts)
cat("repaired:", bnd_repaired, "| dropped:", bnd_dropped,
    "| retained:", nrow(districts), "\n")

# same projected CRS as sites_m
districts_m <- st_transform(districts, utm_epsg) %>%
  mutate(area_km2 = as.numeric(st_area(.)) / 1e6)

stopifnot(st_crs(districts_m) == st_crs(sites_m))  # identical projection
stopifnot(all(districts_m$area_km2 > 0))           # areas must be positive
stopifnot(nrow(districts_m) >= 5)                  # need at least 5 area units

# Match sites to areas
# A site can fall in zero areas (outside the boundary file), exactly one
# (the normal case), or several (if polygons overlap).

hits <- st_intersects(sites_m, districts_m)

site_match_audit <- tibble::tibble(
  site_id   = sites_m$site_id,
  site_name = sites_m$site_name,
  n_matches = lengths(hits)
)
write_csv(site_match_audit, "site_match_audit.csv")

match_breakdown <- site_match_audit %>%
  mutate(match_type = case_when(n_matches == 0 ~ "zero areas",
                                n_matches == 1 ~ "exactly one area",
                                TRUE           ~ "multiple areas")) %>%
  count(match_type, name = "n_sites")
match_breakdown

# sites WITHOUT exactly one match, named individually
unassigned <- site_match_audit %>% filter(n_matches != 1)
unassigned
n_unassigned <- nrow(unassigned)

# Count sites matching exactly one area

keep <- which(lengths(hits) == 1)
assigned <- tibble::tibble(
  site_id     = sites_m$site_id[keep],
  district_id = districts_m$district_id[unlist(hits[keep])]
)

stopifnot(nrow(assigned) + n_unassigned == nrow(sites_m))   # every site accounted for

per_district <- assigned %>% count(district_id, name = "n_sites")

# left_join keeps areas with no branches. Their n_sites is a true zero, not a
# missing value, so it is filled with 0 rather than left as NA.
district_counts <- districts_m %>%
  st_drop_geometry() %>%
  tibble::as_tibble() %>%
  select(district_id, district_name, area_km2) %>%
  left_join(per_district, by = "district_id") %>%
  mutate(n_sites       = tidyr::replace_na(n_sites, 0L),
         sites_per_km2 = n_sites / area_km2) %>%
  select(district_id, district_name, n_sites, area_km2, sites_per_km2) %>%
  arrange(desc(n_sites))

print(district_counts, n = Inf)

# counts total the number of assigned sites
stopifnot(sum(district_counts$n_sites) == nrow(assigned))

cat("areas with at least one branch:", sum(district_counts$n_sites > 0),
    "| areas with none:", sum(district_counts$n_sites == 0), "\n")

# Maps: counts and density

map_data <- districts_m %>%
  left_join(st_drop_geometry(district_counts), by = c("district_id", "district_name"))

cap3 <- wrap_cap(paste0("Sources: ", data_sources$dataset_id[1], " (branches), ",
               data_sources$dataset_id[2], " (boundaries), City of Chicago Data Portal. ",
               "Downloaded ", data_sources$downloaded[1], ". EPSG:", utm_epsg, ". ",
               n_unassigned, " site(s) left unassigned (not exactly one area match)."))

p_count <- ggplot(map_data) +
  geom_sf(aes(fill = n_sites), colour = "grey30", linewidth = 0.2) +
  scale_fill_gradient(name = "Branches\n(count)",
                      low = "#f2f7ff", high = "#08306b", na.value = "grey85") +
  labs(title = "Library branches by community area - Chicago", caption = cap3) +
  theme_bw() + cap_theme

p_density <- ggplot(map_data) +
  geom_sf(aes(fill = sites_per_km2), colour = "grey30", linewidth = 0.2) +
  scale_fill_gradient(name = "Branches\nper km2",
                      low = "#fff5eb", high = "#7f2704", na.value = "grey85") +
  labs(title = "Library branch density by community area - Chicago", caption = cap3) +
  theme_bw() + cap_theme

p_count
p_density

# where the two rankings disagree
rank_compare <- district_counts %>%
  mutate(rank_count   = rank(-n_sites,       ties.method = "min"),
         rank_density = rank(-sites_per_km2, ties.method = "min"),
         rank_shift   = rank_count - rank_density) %>%
  arrange(rank_count)

head(rank_compare, 12)

# the areas that move most between the two maps
rank_compare %>% arrange(desc(abs(rank_shift))) %>%
  select(district_name, n_sites, area_km2, sites_per_km2, rank_count, rank_density, rank_shift) %>%
  head(8)

# ANSWER:
#
# Counting only sites with exactly one area match keeps the totals honest. A site matching zero areas falls outside every polygon in the boundary file and belongs to no area; a site matching several would sit in overlapping polygons and be counted twice if every match were used. The audit file records the match count for every branch, so any discarded site is visible rather than silently dropped.
#
# Keeping the zero-count areas matters just as much. A community area with no library is a real and informative zero - it is the answer to the research question for that neighbourhood - so left_join() followed by replace_na(0) keeps it on the map in the palest colour. Dropping it would leave a hole that a reader would mistake for missing data. A genuinely missing value would stay NA and render in grey, which is why the two are given different colours.
#
# The count and density maps disagree, and that disagreement is the finding. A raw count rewards large community areas simply because they have more room, so the biggest polygons dominate the count map. Dividing by area_km2 removes that advantage, and small dense areas climb - the rank_shift column above lists the areas that move most between the two views.
#
# Both maps are drawn from the same boundaries, the same projection and the same extent, so only the fill differs. They need separate legends because the units differ - a plain count against branches per square kilometre - and forcing one shared scale would make one of the two maps unreadable.


# Save all plots as image files

dir.create("plots", showWarnings = FALSE)
ggsave("plots/p_A.png",       p_A,       width = 8,   height = 3.2, dpi = 150)
ggsave("plots/p_B_count.png", p_B_count, width = 4,   height = 3.2, dpi = 150)
ggsave("plots/p_B_prop.png",  p_B_prop,  width = 4.3, height = 3.2, dpi = 150)
ggsave("plots/p_fine.png",    p_fine,    width = 5,   height = 3,   dpi = 150)
ggsave("plots/p_coarse.png",  p_coarse,  width = 5,   height = 3,   dpi = 150)
ggsave("plots/p_sites.png",   p_sites,   width = 6,   height = 7,   dpi = 150)
ggsave("plots/p_buffers.png", p_buffers, width = 6.6, height = 7,   dpi = 150)
ggsave("plots/p_count.png",   p_count,   width = 6.6, height = 7,   dpi = 150)
ggsave("plots/p_density.png", p_density, width = 6.6, height = 7,   dpi = 150)
