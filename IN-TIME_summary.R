#### Figure production ####

library(readr)
library(dplyr)
library(ggplot2)
library(sf)

# snapshot package versions
# renv::snapshot()

ggplot2::theme_set(cowplot::theme_cowplot())

#### Load and tidy database ####

# DOWNLOAD data from EIDC: https://doi.org/10.5285/fcb8c675-e485-4b8b-9e80-facf7d2b8b03
# IN-TIME Open data available

# NUMBERS refer to the full IN-TIME dataset; and IN-TIME Open

# load and tidy database
# HERE LOAD DATA
dat_n <- readr::read_csv("IN-TIME_Open_global_insect_timeseries.csv", col_types = cols(
  source_data_type = col_character(),
  source_doi_website = col_character(),
  source_publication_year = col_integer(),
  source_title = col_character(),
  source_full_title = col_character(),
  timeseries_id = col_double(),
  timeseries_name = col_character(),
  location_name = col_character(),
  location_latitude = col_double(),
  location_longitude = col_double(),
  location_coordinate_method = col_character(),
  location_spatial_precision = col_character(),
  location_broad_location = col_character(),
  location_country = col_character(),
  sample_id = col_double(),
  sample_plot_id = col_character(),
  sample_latitude = col_double(),
  sample_longitude = col_double(),
  sample_date_start = col_date(format = "%Y-%m-%d"),
  sample_date_end = col_date(format = "%Y-%m-%d"),
  sample_date_type = col_character(),
  sample_date_reported = col_character(),
  sample_effort_reported = col_character(),
  sample_effort_1 = col_double(),
  sample_effort_unit_1 = col_character(),
  sample_effort_2 = col_double(),
  sample_effort_unit_2 = col_character(),
  sample_realm = col_character(),
  sample_data_purpose = col_character(),
  sample_data_purpose_information = col_character(),
  sample_treatment = col_character(),
  sample_treatment_information = col_character(),
  sample_technique = col_character(),
  sample_completeness = col_character(),
  occurrence_id = col_double(),
  occurrence_count_type = col_character(),
  occurrence_count = col_double(),
  occurrence_sex = col_character(),
  occurrence_lifestage = col_character(),
  occurrence_sensitive_data = col_character(),
  taxon_order = col_character(),
  taxon_family = col_character(),
  taxon_name_preferred = col_character(),
  taxon_authority = col_character(),
  taxon_certainty = col_character(),
  taxon_name_entered = col_character(),
  taxon_name_in_source = col_character(),
  taxonomy_notes = col_character()))

# biogeographic realms for Olson
realms <- sf::read_sf("data/realms.shp")

#### Data summary ####

# number of records
length(unique(dat_n$occurrence_id))
# 4951151; 3747892

# number of sources
length(unique(dat_n$source_title))
# 146; 128

# number of records per source
r_source <- dat_n %>%
  dplyr::count(source_title, name = "records") %>% 
  dplyr::arrange(-records)

# top 5
sum(r_source$records[1:5])

# all others
sum(r_source$records[6:nrow(r_source)])

# assemblage time series (unique combinations of source_title, location_latitude, location_longitude, and sample_technique)
ts <- dat_n %>% 
  # group by attributes that should be the same within an assemblage time series 
  # allowed to change between samples include sample_id, dates, occurrence_id, and sampling effort
  dplyr::group_by(source_title, location_latitude, location_longitude, sample_technique) %>% 
  dplyr::mutate(ts_id = dplyr::cur_group_id()) %>% 
  dplyr::ungroup() %>% 
  dplyr::mutate(ts_name = paste0(source_title, "_", ts_id))

# number of assemblage time series
length(unique(ts$ts_id))
# 12129; 9618

# number of time series per study
ts_source <- ts %>% 
  dplyr::distinct(ts_id, .keep_all = TRUE) %>% 
  dplyr::group_by(source_title) %>%
  dplyr::summarise(count = n())

# median time series per study
median(ts_source$count)
# minimum time series per study
min(ts_source$count)
# maximum time series per study
max(ts_source$count)

# span of time series
ts_yrs <- ts %>% 
  dplyr::mutate(sample_date_start_year = as.numeric(format(sample_date_start, "%Y")),
                sample_date_end_year = as.numeric(format(sample_date_end, "%Y"))) %>% 
  dplyr::group_by(ts_name) %>% 
  dplyr::summarise(min_year = min(sample_date_start_year),
                   max_year = max(sample_date_end_year)) %>% 
  dplyr::mutate(span = (max_year - min_year) + 1)

# median span of time series 
median(ts_yrs$span)
# minimum span of time series 
min(ts_yrs$span)
# maximum span of time series 
max(ts_yrs$span)

## number of sampling occasions
socc <- ts %>% 
  dplyr::group_by(ts_name) %>% 
  dplyr::summarise(samp_occ = dplyr::n_distinct(sample_date_start), 
                   samp_occ_yrs = dplyr::n_distinct(as.numeric(format(sample_date_start, "%Y")))) %>% 
  dplyr::left_join(ts_yrs, by = "ts_name")

# median number of sampling occasions per time series 
median(socc$samp_occ)
# minimum 
min(socc$samp_occ)
# maximum  
max(socc$samp_occ)

# median number of years sampled per time series 
median(socc$samp_occ_yrs)
# minimum 
min(socc$samp_occ_yrs)
# maximum  
max(socc$samp_occ_yrs)

# time series sampled at least once a year across their entire span
nrow(dplyr::filter(socc, samp_occ_yrs == span))

# population time series (unique combinations of source_title, location_latitude, location_longitude, and sample_technique)
ts_pop <- dat_n %>% 
  # group by attributes that should be the same within a population time series 
  dplyr::group_by(source_title, location_latitude, location_longitude, sample_technique, taxon_name_preferred) %>% 
  dplyr::mutate(ts_pop_id = dplyr::cur_group_id()) %>% 
  dplyr::ungroup() %>% 
  dplyr::mutate(ts_pop_name = paste0(source_title, "_", taxon_name_preferred, ts_pop_id))

# number of population time series
length(unique(ts_pop$ts_pop_id))
# 621518; 454542

ts_pop_spp <- ts_pop %>% 
  # remove subspecies text in names
  dplyr::mutate(taxon_name_preferred = stringr::str_replace(taxon_name_preferred, " subsp. \\w+", "")) %>% 
  # is the record resolved to species level (i.e., two words)?
  dplyr::mutate(word_count = stringr::str_count(taxon_name_preferred, "\\S+")) %>% 
  # only records resolved to species level
  dplyr::filter(word_count == 2)

# number of population time series resolved to species level
length(unique(ts_pop_spp$ts_pop_id))
# 305547; 154055

# number of orders
length(unique(dat_n$taxon_order))
# 24 (out of 43 total insect orders [length(insect_orders)]); 24

# number of families
length(unique(dat_n$taxon_family))
# 565; 553

# years
d_year <- dat_n %>% 
  dplyr::mutate(date_start_year = as.numeric(format(sample_date_start, "%Y")),
                date_end_year = as.numeric(format(sample_date_end, "%Y")))

# minimum year
min(d_year$date_start_year)
# 1750; 1750

# maximum year
max(d_year$date_end_year)
# 2023; 2023

# experimental treatment time series
# unique(dat_n$sample_treatment)
ts_treat <- ts %>%
  dplyr::filter(sample_treatment %in% c("TREATMENT_1", "TREATMENT_2", "TREATMENT_3", "TREATMENT_4", "TREATMENT_5", "TREATMENT_6", "TREATMENT_7", "TREATMENT_8", "TREATMENT_9", "TREATMENT_10", "TREATMENT_11")) %>%
  dplyr::summarise(dplyr::n_distinct(ts_id))

# number of experimental treatment time series
ts_treat[[1]]

# proportion of experimental treatment time series
(ts_treat[[1]] / length(unique(ts$ts_id))) * 100

# post-event time series
# unique(dat_n$sample_data_purpose)
ts_purpose <- ts %>%
  dplyr::filter(sample_data_purpose %in% c("POST_EVENT_POLLUTION", "POST_EVENT_INVASIVES", "POST_EVENT_WEATHER", "POST_RESTORATION", "POST_EVENT", "POST_REINTRODUCTION")) %>%
  dplyr::summarise(dplyr::n_distinct(ts_id))

# number of post-event time series
ts_purpose[[1]]

# proportion of post-event time series
(ts_purpose[[1]] / length(unique(ts$ts_id))) * 100

## species

# distinct species records
dis_spp_r <- ts %>% 
  # remove subspecies text in names
  dplyr::mutate(taxon_name_preferred = stringr::str_replace(taxon_name_preferred, " subsp. \\w+", "")) %>% 
  # is the record resolved to species level (i.e., two words)?
  dplyr::mutate(word_count = stringr::str_count(taxon_name_preferred, "\\S+")) %>% 
  # only records resolved to species level
  dplyr::filter(word_count == 2)

# number of species-level records
nrow(dis_spp_r)
# 2762064; 1633150

# unique species
dis_spp <- dis_spp_r %>% 
  dplyr::distinct(taxon_name_preferred, .keep_all = TRUE)

# number of unique species recorded
nrow(dis_spp)
# 10975; 10370

## number of unique taxonomic units per time series
ut <- ts %>% 
  dplyr::group_by(ts_name) %>% 
  dplyr::summarise(unique_tax = dplyr::n_distinct(taxon_name_preferred))

# median number of unique taxonomic units of time series 
median(ut$unique_tax)
# minimum 
min(ut$unique_tax)
# maximum 
max(ut$unique_tax)

## number of unique species per time series
us <- dis_spp_r %>% 
  dplyr::group_by(ts_name) %>% 
  dplyr::summarise(unique_tax = dplyr::n_distinct(taxon_name_preferred))

# median number of unique taxonomic units of time series 
median(us$unique_tax)
# maximum 
max(us$unique_tax)

##### Realms #####

# number of records per realm
r_realm <- dat_n %>%
  dplyr::count(sample_realm, name = "records")

# number of studies per realm
stud_realm <- dat_n %>%
  dplyr::group_by(sample_realm) %>%
  dplyr::summarise(sources = dplyr::n_distinct(source_title))

# number of time series per realm
ts_realm <- ts %>%
  dplyr::group_by(sample_realm) %>%
  dplyr::summarise(ts = dplyr::n_distinct(ts_id))

# number of species-level records per realm
spr_realm <- dis_spp_r %>%
  dplyr::count(sample_realm, name = "spp_n")

# orders, families, species
ord_realm <- dat_n %>%
  dplyr::group_by(sample_realm) %>%
  dplyr::summarise(orders = dplyr::n_distinct(taxon_order))

fam_realm <- dat_n %>%
  dplyr::group_by(sample_realm) %>%
  dplyr::summarise(families = dplyr::n_distinct(taxon_family))

sp_realm <- dis_spp %>%
  dplyr::count(sample_realm, name = "spp")

realm_out <- dplyr::left_join(r_realm, stud_realm, by = "sample_realm") %>%
  dplyr::left_join(ts_realm, by = "sample_realm") %>%
  dplyr::left_join(spr_realm, by = "sample_realm") %>%
  dplyr::left_join(ord_realm, by = "sample_realm") %>%
  dplyr::left_join(fam_realm, by = "sample_realm") %>%
  dplyr::left_join(sp_realm, by = "sample_realm")

##### Taxonomic #####

## Order

# number of records per order
r_order <- dat_n %>%
  dplyr::count(taxon_order, name = "records")

# number of studies per order
stud_order <- dat_n %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::summarise(sources = dplyr::n_distinct(source_title))

# number of time series per order
ts_order <- ts %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::summarise(ts = dplyr::n_distinct(ts_id))

# number of species-level records per order
spr_order <- dis_spp_r %>%
  dplyr::count(taxon_order, name = "spp_n")

# families, species
fam_order <- dat_n %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::summarise(families = dplyr::n_distinct(taxon_family))

sp_order <- dis_spp %>%
  dplyr::count(taxon_order, name = "spp")

order_out <- dplyr::left_join(r_order, stud_order, by = "taxon_order") %>%
  dplyr::left_join(ts_order, by = "taxon_order") %>%
  dplyr::left_join(spr_order, by = "taxon_order") %>%
  dplyr::left_join(fam_order, by = "taxon_order") %>%
  dplyr::left_join(sp_order, by = "taxon_order")

## Family

# number of records per family
r_family <- dat_n %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::count(taxon_family, name = "records")

# number of studies per family
stud_family <- dat_n %>%
  dplyr::group_by(taxon_order, taxon_family) %>%
  dplyr::summarise(sources = dplyr::n_distinct(source_title))

# number of time series per family
ts_family <- ts %>%
  dplyr::group_by(taxon_order, taxon_family) %>%
  dplyr::summarise(ts = dplyr::n_distinct(ts_id))

# number of species-level records per family
spr_family <- dis_spp_r %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::count(taxon_family, name = "spp_n")

# species
sp_family <- dis_spp %>%
  dplyr::group_by(taxon_order) %>%
  dplyr::count(taxon_family, name = "spp")

family_out <- dplyr::left_join(r_family, stud_family, by = dplyr::join_by(taxon_order, taxon_family)) %>%
  dplyr::left_join(ts_family, by = dplyr::join_by(taxon_order, taxon_family)) %>%
  dplyr::left_join(spr_family, by = dplyr::join_by(taxon_order, taxon_family)) %>%
  dplyr::left_join(sp_family, by = dplyr::join_by(taxon_order, taxon_family))

##### Sample techniques #####

# number of records per technique
r_technique <- dat_n %>%
  dplyr::count(sample_technique, name = "records")

# number of studies per technique
stud_technique <- dat_n %>%
  dplyr::group_by(sample_technique) %>%
  dplyr::summarise(sources = dplyr::n_distinct(source_title))

# number of time series per technique
ts_technique <- ts %>%
  dplyr::group_by(sample_technique) %>%
  dplyr::summarise(ts = dplyr::n_distinct(ts_id))

# number of species-level records per technique
spr_technique <- dis_spp_r %>%
  dplyr::count(sample_technique, name = "spp_n")

# orders, families, species
ord_technique <- dat_n %>%
  dplyr::group_by(sample_technique) %>%
  dplyr::summarise(orders = dplyr::n_distinct(taxon_order))

fam_technique <- dat_n %>%
  dplyr::group_by(sample_technique) %>%
  dplyr::summarise(families = dplyr::n_distinct(taxon_family))

sp_technique <- dis_spp %>%
  dplyr::count(sample_technique, name = "spp")

technique_out <- dplyr::left_join(r_technique, stud_technique, by = "sample_technique") %>%
  dplyr::left_join(ts_technique, by = "sample_technique") %>%
  dplyr::left_join(spr_technique, by = "sample_technique") %>%
  dplyr::left_join(ord_technique, by = "sample_technique") %>%
  dplyr::left_join(fam_technique, by = "sample_technique") %>%
  dplyr::left_join(sp_technique, by = "sample_technique")

##### Biogeographic realms #####

# convert records to points
points <- sf::st_as_sf(dat_n, coords = c("location_longitude", "location_latitude"), crs = 4326)

# simplify geometries
realms_simplified <- sf::st_simplify(realms, dTolerance = 0.01)

# join points to realms
points_realms <- sf::st_join(points, realms_simplified, left = TRUE)

df_points_realms <- as.data.frame(points_realms)

dat_bio <- df_points_realms %>%
  dplyr::mutate(REALM = dplyr::case_match(REALM,
                                          "NA" ~ "Nearctic",
                                          "PA" ~ "Palearctic",
                                          "NT" ~ "Neotropic",
                                          "IM" ~ "Indo-Malay",
                                          "AT" ~ "Afrotropic",
                                          "OC" ~ "Oceania",
                                          "AN" ~ "Antarctic",
                                          "AA" ~ "Australasia")) %>%
  # join time series info
  dplyr::left_join(dplyr::select(ts, sample_id, occurrence_id, ts_id), ., by = dplyr::join_by(sample_id, occurrence_id))

# NA realms
ms <- dplyr::distinct(dat_bio, ts_id, .keep_all = TRUE) %>%
  dplyr::filter(is.na(REALM))

# fix missing realms
fix_ms <- ms %>%
  dplyr::select(occurrence_id, REALM) %>%
  dplyr::mutate(REALM = c(REALM = c(rep("Palearctic", 3), rep("Nearctic", 5), "Palearctic", "Nearctic", rep("Palearctic", 2), rep("Nearctic", 2), rep("Palearctic", 2), "Nearctic", rep("Palearctic", 8), rep("Nearctic", 3), rep("Palearctic", 2), "Nearctic", "Palearctic")))

dat_bio <- dat_bio %>%
  dplyr::rows_update(dplyr::select(fix_ms,  occurrence_id, REALM), by = "occurrence_id")

# number of records per biogeographic realm
r_bio <- dat_bio %>%
  dplyr::count(REALM, name = "records")

# number of studies per biogeographic realm
stud_bio <- dat_bio %>%
  dplyr::group_by(REALM) %>%
  dplyr::summarise(sources = dplyr::n_distinct(source_title))

# number of time series per biogeographic realm
ts_bio <- dat_bio %>%
  dplyr::group_by(REALM) %>%
  dplyr::summarise(ts = dplyr::n_distinct(ts_id))

# number of species-level records per biogeographic realm
spr_bio <- dplyr::left_join(dplyr::select(dis_spp_r, sample_id, occurrence_id), dat_bio, by = dplyr::join_by(sample_id, occurrence_id)) %>%
  dplyr::count(REALM, name = "spp_n")

# orders, families, species
ord_bio <- dat_bio %>%
  dplyr::group_by(REALM) %>%
  dplyr::summarise(orders = dplyr::n_distinct(taxon_order))

fam_bio <- dat_bio %>%
  dplyr::group_by(REALM) %>%
  dplyr::summarise(families = dplyr::n_distinct(taxon_family))

sp_bio <- dplyr::left_join(dplyr::select(dis_spp, sample_id, occurrence_id, taxon_name_entered, word_count), dat_bio, by = dplyr::join_by(sample_id, occurrence_id)) %>%
  dplyr::count(REALM, name = "spp")

bio_out <- dplyr::left_join(r_bio, stud_bio, by = "REALM") %>%
  dplyr::left_join(ts_bio, by = "REALM") %>%
  dplyr::left_join(spr_bio, by = "REALM") %>%
  dplyr::left_join(ord_bio, by = "REALM") %>%
  dplyr::left_join(fam_bio, by = "REALM") %>%
  dplyr::left_join(sp_bio, by = "REALM")

#### Fig 2 - spatial plot ####

# basemap
world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

## spatial realm

# records spatial
r_sf_realm <- dat_n %>%
  # # drop records without lat long
  # tidyr::drop_na(location_longitude, location_latitude, sample_realm) %>%
  dplyr::count(source_title, location_latitude, location_longitude, sample_technique, sample_realm) %>% 
  sf::st_as_sf(coords = c("location_longitude", "location_latitude"), crs = 4326) %>% 
  # neaten names
  dplyr::mutate(sample_realm = dplyr::case_match(sample_realm,
                                                 "TERRESTRIAL" ~ "Terrestrial",
                                                 "FRESHWATER" ~ "Freshwater", 
                                                 "TERR_FRESH" ~ "Terrestrial-freshwater")) %>% 
  # as factor
  dplyr::mutate(sample_realm = factor(sample_realm, levels = c("Terrestrial", "Freshwater", "Terrestrial-freshwater")))

p_sf_realm <- ggplot(world) +
  # colour = NA removes country borders
  geom_sf(fill = "grey80", colour = NA) +
  geom_sf(data = r_sf_realm, aes(size = n, colour = sample_realm), alpha = 0.7) +
  coord_sf(crs = "+proj=moll", xlim = c(-17596912, 17839433)) +
  scale_colour_manual(values = c("#66c2a5", "#8da0cb", "#fc8d62")) +
  guides(size = "none") +
  theme_void() +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        plot.margin = margin(-10, -10, -10, -10, "pt"))

## bars

# number of records per realm
r_realm <- dat_n %>% 
  dplyr::count(sample_realm) %>% 
  # percentages
  dplyr::mutate(frac = n / sum(n)) %>% 
  dplyr::mutate(ymax = cumsum(frac)) %>% 
  dplyr::mutate(ymin = c(0, head(.$ymax, n = -1))) %>% 
  # neaten names
  dplyr::mutate(sample_realm = dplyr::case_match(sample_realm,
                                                 "TERRESTRIAL" ~ "Terrestrial",
                                                 "FRESHWATER" ~ "Freshwater", 
                                                 "TERR_FRESH" ~ "Terrestrial/freshwater")) %>% 
  # as factor
  dplyr::mutate(sample_realm = factor(sample_realm, levels = c("Terrestrial", "Freshwater", "Terrestrial/freshwater"))) %>% 
  dplyr::mutate(label_pos = (ymax + ymin) / 2)

# bar records per realm
p_r_realm <- ggplot(r_realm, aes(x = sample_realm, y = n, fill = sample_realm)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("#66c2a5", "#8da0cb", "#fc8d62")) +
  scale_y_continuous(limits = c(NA, max(r_realm$n) * 1.1)) +
  labs(title = "Records") +
  theme_void() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5))

# number of time series per realm
ts_realm <- dat_n %>% 
  # unique time series
  dplyr::distinct(source_title, location_latitude, location_longitude, sample_technique, .keep_all = TRUE) %>% 
  dplyr::count(sample_realm) %>% 
  # percentages
  dplyr::mutate(frac = n / sum(n)) %>% 
  dplyr::mutate(ymax = cumsum(frac)) %>% 
  dplyr::mutate(ymin = c(0, head(.$ymax, n = -1))) %>% 
  # neaten names
  dplyr::mutate(sample_realm = dplyr::case_match(sample_realm,
                                                 "TERRESTRIAL" ~ "Terrestrial",
                                                 "FRESHWATER" ~ "Freshwater", 
                                                 "TERR_FRESH" ~ "Terrestrial/freshwater")) %>% 
  # as factor
  dplyr::mutate(sample_realm = factor(sample_realm, levels = c("Terrestrial", "Freshwater", "Terrestrial/freshwater"))) %>% 
  dplyr::mutate(label_pos = (ymax + ymin) / 2)

# bar time series per realm 
p_ts_realm <- ggplot(ts_realm, aes(x = sample_realm, y = n, fill = sample_realm)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("#66c2a5", "#8da0cb", "#fc8d62")) +
  scale_y_continuous(limits = c(NA, max(ts_realm$n) * 1.1)) +
  labs(title = "Time series") +
  theme_void() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5))

# combined figure
p_comb_spatial <- cowplot::plot_grid(
  p_sf_realm, 
  cowplot::plot_grid(p_r_realm,
                     p_ts_realm, nrow = 2, labels = c("b", "c")), ncol = 2, rel_widths = c(1, 0.3), labels = c("a", "")) +
  theme(plot.background = ggplot2::element_rect(fill = "white", colour = "white"))

ggplot2::ggsave("outputs/Fig_2_spatial_comb.pdf", plot = p_comb_spatial, width = 9, height = 4, units = "in", dpi = 600)

#### Fig 3 - treemap families ####

# treemap for insect orders with families
tree_fam_func <- function(dat, col_pal, level) {
  
  df <- dat %>% 
    dplyr::group_by(taxon_order) %>%
    # distinct time series
    {if (level == "ts") dplyr::distinct(., ts_id, taxon_family, .keep_all = TRUE) else .} %>% 
    dplyr::count(taxon_family) %>% 
    tidyr::drop_na()
  
  p <- ggplot2::ggplot(df, ggplot2::aes(area = n, fill = taxon_order, subgroup = taxon_order, group = taxon_family)) +
    # families
    treemapify::geom_treemap(colour = "grey40") +
    # order
    treemapify::geom_treemap_subgroup_border(colour = "grey70") +
    # family text
    treemapify::geom_treemap_text(aes(label = taxon_family), colour = "black", place = "centre", min.size = 10) +
    ggplot2::scale_fill_manual(values = col_pal) +
    ggplot2::theme(legend.position = "none")
  
}

# records per order
r_ord <- dat_n %>% 
  dplyr::count(taxon_order) 

# records per family
r_fam <- dat_n %>% 
  dplyr::count(taxon_family) 

# time series per order
ts_ord <- ts %>% 
  dplyr::distinct(ts_id, taxon_order) %>%
  dplyr::count(taxon_order)

# time series per family
ts_fam <- ts %>% 
  dplyr::distinct(ts_id, taxon_family) %>%
  dplyr::count(taxon_family)

# specify colours for orders
col_pal <- c("Archaeognatha" = "grey90", "Blattodea" = "grey90", "Coleoptera" = "#87CEEB", "Dermaptera" = "grey90", "Diptera" = "#FFDAB9", "Embioptera" = "grey90", "Ephemeroptera" = "#EEE8AA", "Hemiptera" = "#F08080", "Hymenoptera" = "grey90", "Lepidoptera" = "#D8BFD8", "Mantodea" = "grey90", "Mecoptera" = "grey90", "Megaloptera" = "grey90", "Neuroptera" = "grey90", "Odonata" = "grey90", "Orthoptera" = "grey90", "Phasmida" = "grey90",      "Plecoptera" = "#7FFFD4", "Psocodea" = "grey90", "Raphidioptera" = "grey90", "Siphonaptera" = "grey90", "Thysanoptera" = "grey90", "Trichoptera" = "#B0E0E6", "Zygentoma" = "grey90")

# treemap of records (observations) per insect family
tree_fam <- tree_fam_func(dat = dat_n, col_pal = col_pal, level = "records")

# legend
fake_data <- data.frame(taxon_order = factor(c("Lepidoptera", "Trichoptera", "Diptera", "Coleoptera", "Ephemeroptera", "Plecoptera", "Hemiptera", "Other"), levels = c("Lepidoptera", "Trichoptera", "Diptera", "Coleoptera", "Ephemeroptera", "Plecoptera", "Hemiptera", "Other")), value = 1)

# fake plot
p_fake <- ggplot(fake_data, aes(x = taxon_order, y = value, fill = taxon_order)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = c("#D8BFD8", "#B0E0E6", "#FFDAB9", "#87CEEB", "#EEE8AA", "#7FFFD4", "#F08080", "grey90")) +
  labs(fill = "")

# get the legend
leg <- cowplot::get_legend(p_fake)

tree_fake_comb <- cowplot::plot_grid(tree_fam, leg, ncol = 2, rel_widths = c(1, 0.2))

## bar time series

ts_ord_tot <- ts_ord %>% 
  dplyr::arrange(n)

ts_ord_realm <- ts %>% 
  dplyr::group_by(sample_realm) %>% 
  dplyr::distinct(ts_id, taxon_order) %>%
  dplyr::count(taxon_order) %>% 
  # neaten names
  dplyr::mutate(sample_realm = dplyr::case_match(sample_realm,
                                                 "TERRESTRIAL" ~ "Terrestrial", "FRESHWATER" ~ "Freshwater", "TERR_FRESH" ~ "Terrestrial/freshwater")) %>% 
  # as factor
  dplyr::mutate(sample_realm = factor(sample_realm, levels = c("Terrestrial", "Freshwater", "Terrestrial/freshwater")))

ts_ord_bar <- ts_ord_realm %>% 
  dplyr::mutate(taxon_order = dplyr::case_when(taxon_order %in% c("Blattodea", "Thysanoptera", "Zygentoma", "Dermaptera", "Psocodea", "Embioptera", "Mantodea", "Archaeognatha", "Siphonaptera", "Mecoptera", "Phasmida", "Raphidioptera") ~ "Other", .default = taxon_order)) %>%
  dplyr::group_by(taxon_order, sample_realm) %>%
  dplyr::summarise(n = sum(n)) %>% 
  dplyr::mutate(taxon_order = factor(taxon_order, levels = c("Other", ts_ord_tot$taxon_order)))

ts_ord_sum <- ts_ord_bar %>% 
  dplyr::group_by(taxon_order) %>% 
  dplyr::summarise(n = sum(n))

# stacked bar plot
ts_bar <- ggplot(ts_ord_bar, aes(x = taxon_order, y = n)) +
  geom_bar(stat = "identity", aes(fill = sample_realm)) +
  geom_text(data = ts_ord_sum, aes(x = taxon_order, y = n, label = n), position = position_stack(vjust = 1), hjust = -0.1) +
  scale_fill_manual(name = "Realm", values = c("#66c2a5", "#8da0cb", "#fc8d62")) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, .06))) +
  labs(y = "Number of time series") +
  theme(legend.position = "inside",
        legend.position.inside = c(0.7, 0.3),
        legend.title = element_blank(),
        axis.title.y = element_blank(),
        plot.margin = unit(c(0.2, 0.5, 0.2, 0.5), "cm"))

## combine

p_tree_comb <- cowplot::plot_grid(
  cowplot::plot_grid(NULL, tree_fake_comb, ncol = 2, rel_widths = c(0.02, 1), labels = c("a", "")), 
  ts_bar, 
  nrow = 2, rel_heights = c(1, 0.6), labels = c("", "b")) +
  theme(plot.background = ggplot2::element_rect(fill = "white", colour = "white"))

ggplot2::ggsave("outputs/Fig_3_tree_comb.pdf", plot = p_tree_comb, width = 10, height = 10, units = "in", dpi = 600)

#### Fig 4 - taxonomic coverage ####

# distinct species records
dis_spp <- dat_n %>% 
  # remove subspecies text in names
  dplyr::mutate(taxon_name_preferred = stringr::str_replace(taxon_name_preferred, " subsp. \\w+", "")) %>% 
  # is the record resolved to species level (i.e., two words)?
  dplyr::mutate(word_count = stringr::str_count(taxon_name_preferred, "\\S+")) %>% 
  # only records resolved to species level
  dplyr::filter(word_count == 2) %>% 
  # unique species records
  dplyr::distinct(taxon_name_preferred, .keep_all = TRUE) 

## order level

tax_stork <- data.frame(taxon_order = c("Archaeognatha", "Zygentoma", "Ephemeroptera", "Odonata", "Orthoptera", "Phasmida", "Embioptera", "Grylloblattodea", "Mantophasmatodea", "Plecoptera", "Dermaptera", "Zoraptera", "Mantodea", "Blattodea", "Psocoptera", "Phthiraptera", "Thysanoptera", "Hemiptera", "Hymenoptera", "Strepsiptera", "Coleoptera", "Neuroptera", "Megaloptera", "Raphidioptera", "Trichoptera", "Lepidoptera", "Diptera", "Siphonaptera", "Mecoptera"), n_spp = c(513, 560, 3240, 5899, 23855, 3014, 463, 34, 15, 3743, 1978, 37, 2400, 7314, 5720, 5102, 5864, 103590, 116861, 609, 386500, 5868, 354, 254, 14391, 157338, 155477, 2075, 757)) %>% 
  # match stork name to our database name
  dplyr::mutate(taxon_order = dplyr::case_match(taxon_order, "Psocoptera" ~ "Psocodea", .default = taxon_order))

sp_ord <- dis_spp %>% 
  dplyr::count(taxon_order) 

# total number of orders
sum(!is.na(sp_ord$taxon_order))
# 15 orders represented; 15

tax_cov <- dplyr::left_join(sp_ord, tax_stork, by = "taxon_order") %>% 
  dplyr::mutate(perc = (n / n_spp) * 100)

# plot
p_tax_cov <- ggplot(data = tax_cov, aes(x = log10(n_spp), y = log10(n))) +
  # 10% line
  geom_abline(slope = 1, intercept = log10(0.1), lty = 2, colour = "#238b45") +
  # 1% line
  geom_abline(slope = 1, intercept = log10(0.01), lty = 2, colour = "#74c476") +
  # 0.1% line
  geom_abline(slope = 1, intercept = log10(0.001), lty = 2, colour = "#bae4b3") +
  annotate(geom = "label",
           label = c("10%", "1%", "0.1%"),
           x = c(log10(300000), log10(300000), log10(250000)),
           y = c(log10(300000 * 0.1), log10(300000 * 0.01), log10(250000 * 0.001)),
           colour = c("#238b45", "#74c476", "#bae4b3"),
           alpha = 0.5) +
  geom_point() +
  ggrepel::geom_text_repel(aes(label = taxon_order),
                           min.segment.length = unit(0, 'lines'),
                           force = 20,
                           force_pull = 0.5,
                           colour = "grey40") +
  coord_equal() +
  scale_x_continuous(name = "Estimated described species", breaks = log10(c(1, 10, 100, 1000, 10000, 100000)), labels = c("1", "10", "100", "1,000", "10,000", "100,000")) +
  scale_y_continuous(name = "Species represented in database", breaks = log10(c(1, 10, 100, 1000, 10000, 100000)), labels = c("1", "10", "100", "1,000", "10,000", "100,000"))

## family level

# # number of described species per family from Andy Purvis (mainly from Zhang 2011 Zootaxa 3148:7-327)
# tax_ap <- read.csv("data/Arthropod families in PREDICTS with global S share.csv")

nrow(dplyr::filter(dat_n, is.na(taxon_family)))
# 21612 NAs; 20760

sp_fam <- dis_spp %>% 
  dplyr::group_by(taxon_order) %>% 
  dplyr::count(taxon_family) %>% 
  # collapse families together where appropriate - see tax_ap
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Anobiidae", "Ptinidae"), "Ptinidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Aphodiidae", "Scarabaeidae"), "Scarabaeidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Apionidae", "Brentidae"), "Brentidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Brachyceridae", "Curculionidae"), "Curculionidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Cetoniidae", "Scarabaeidae"), "Scarabaeidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Dasytidae", "Melyridae"), "Melyridae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Dryophthoridae", "Curculionidae"), "Curculionidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Dynastidae", "Scarabaeidae"), "Scarabaeidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Helophoridae", "Hydrophilidae"), "Hydrophilidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Hydrochidae", "Hydrophilidae"), "Hydrophilidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Malachiidae", "Melyridae"), "Melyridae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Melolonthidae", "Scarabaeidae"), "Scarabaeidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Rhynchitidae", "Attelabidae"), "Attelabidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Rutelidae", "Scarabaeidae"), "Scarabaeidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Caliscelidae", "Issidae"), "Issidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Eumenidae", "Vespidae"), "Vespidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Pantheidae", "Noctuidae"), "Noctuidae", taxon_family)) %>%
  dplyr::mutate(taxon_family = ifelse(taxon_family %in% c("Synthemistidae", "Corduliidae"), "Corduliidae", taxon_family)) %>%
  dplyr::group_by(taxon_order, taxon_family) %>%
  dplyr::summarise(n = sum(n))

# total number of families
sum(!is.na(sp_fam$taxon_family))
# 365 families represented; 359

tax_cov_fam <- dplyr::left_join(sp_fam, tax_ap, by = c("taxon_family" = "Family")) %>% 
  dplyr::rename(n_spp = Global_S_described) %>% 
  dplyr::mutate(perc = (n / n_spp) * 100)

tax_cov_fam_sub <- dplyr::filter(tax_cov_fam, taxon_order %in% c("Lepidoptera", "Trichoptera", "Diptera", "Coleoptera", "Ephemeroptera", "Plecoptera", "Hemiptera")) %>% 
  dplyr::mutate(taxon_order_fact = factor(taxon_order, levels = c("Lepidoptera", "Trichoptera", "Diptera", "Coleoptera", "Ephemeroptera", "Plecoptera", "Hemiptera")))

# facetted plot
p_tax_cov_fam_fc <- ggplot(data = tax_cov_fam_sub, aes(x = log10(n_spp), y = log10(n))) +
  facet_wrap(~taxon_order_fact, ncol = 2) +
  # 10% line
  geom_abline(slope = 1, intercept = log10(0.1), lty = 2, colour = "#238b45") +
  # 1% line
  geom_abline(slope = 1, intercept = log10(0.01), lty = 2, colour = "#74c476") +
  # 0.1% line
  geom_abline(slope = 1, intercept = log10(0.001), lty = 2, colour = "#bae4b3") +
  geom_point() + 
  coord_equal() +
  scale_x_continuous(name = "Estimated described species", breaks = log10(c(1, 100, 10000)), labels = c("1", "100", "10,000")) +
  scale_y_continuous(name = "Species represented in database", breaks = log10(c(1, 10, 100, 1000, 10000, 100000)), labels = c("1", "10", "100", "1,000", "10,000", "100,000"))

## combine

tax_cov_comb <- cowplot::plot_grid(p_tax_cov, p_tax_cov_fam_fc, ncol = 2, labels = "auto") +
  ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = "white"))

ggplot2::ggsave("outputs/Fig_4_tax_cov_comb.pdf", plot = tax_cov_comb, width = 9, height = 6, units = "in", dpi = 600)

#### Fig 5 - cumulative records, time series span, sampling occasions, sampling across years ####

## records

# records per year
r_year <- dat_n %>%
  dplyr::mutate(sample_date_start_year = as.numeric(format(sample_date_start, "%Y"))) %>% 
  # number of records per year
  dplyr::count(sample_date_start_year)

# cumulative records
r_year$cumsum <- cumsum(r_year$n)

# proportion post-1970
((max(r_year$cumsum) - r_year[r_year$sample_date_start_year == 1969, ]$cumsum) / max(r_year$cumsum)) * 100

# plot cumulative records per year
p_r_cumsum_both <- ggplot2::ggplot(r_year, ggplot2::aes(x = sample_date_start_year, y = cumsum)) +
  ggplot2::geom_line() +
  ggplot2::scale_x_continuous(name = "Year") +
  ggplot2::scale_y_continuous(name = "Records in database", breaks = c(0, 1000000, 2000000, 3000000, 4000000, 5000000), labels = c("0", "1,000,000", "2,000,000", "3,000,000", "4,000,000", "5,000,000")) +
  ggplot2::theme(legend.position = "none")

# plot cumulative records per year 1950 onwards
p_r_cumsum_1950 <- p_r_cumsum_both +
  ggplot2::scale_x_continuous(name = "Year", limits = c(1950, NA)) +
  ggplot2::geom_point(ggplot2::aes(size = n), colour = "grey", alpha = 0.5)

p_r_cumsum <- p_r_cumsum_both +
  ggplot2::scale_x_continuous(name = "", breaks = c(1750, 1850, 1950)) +
  ggplot2::scale_y_continuous(name = "", breaks = c(0, 1000000, 2000000, 3000000, 4000000, 5000000), labels = c("", "", "", "", "", "")) +
  ggplot2::geom_point(ggplot2::aes(size = n), colour = "grey", alpha = 0.2)

# combine
p_comb_cumsum <- cowplot::ggdraw(p_r_cumsum_1950) +
  cowplot::draw_plot(p_r_cumsum, x = 0.25, y = 0.45, width = 0.4, height = 0.5)

## span of time series

ts_yrs_cat <- ts_yrs %>%
  dplyr::mutate(span_cat = cut(span, breaks = c(-Inf, 10, 20, 30, 50, Inf), labels = c("<10", "10-19", "20-29", "30-49", "50+"), right = FALSE))

p_span <- ggplot(data = ts_yrs_cat, aes(x = span_cat)) +
  geom_bar() +
  geom_text(aes(label = after_stat(count), y = after_stat(count)), stat = "count", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0, .1))) +
  #scale_fill_viridis_d(option = "B") +
  labs(x = "Span of time series (years)", y = "Number of time series") +
  theme(legend.position = "none")

## number of sampling occasions per time series

socc_cat <- socc %>%
  dplyr::mutate(samp_occ_cat = cut(samp_occ, breaks = c(-Inf, 4, 7, 10, 20, 50, Inf), labels = c("1-3", "4-6", "7-9", "10-19", "20-49", "50+"), right = FALSE))

p_socc <- ggplot(socc_cat, aes(x = samp_occ_cat)) +
  geom_bar() +
  geom_text(aes(label = after_stat(count), y = after_stat(count)), stat = "count", vjust = -0.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Sampling occasions", y = "Number of time series")

## most sampled years

samp_yrs <- ts %>% 
  dplyr::mutate(sample_date_start_year = as.numeric(format(sample_date_start, "%Y"))) %>% 
  dplyr::group_by(sample_date_start_year) %>% 
  dplyr::summarise(count = dplyr::n_distinct(ts_name))

(sum(dplyr::filter(samp_yrs, sample_date_start_year >= 1990)$count) / sum(samp_yrs$count)) * 100

p_samp_yrs <- ggplot(samp_yrs, aes(x = sample_date_start_year, y = count)) +
  geom_bar(stat = "identity") +
  ggplot2::scale_x_continuous(name = "Year", limits = c(1950, NA), breaks = seq(1950, 2020, by = 5)) +
  labs(x = "Year", y = "Number of time series sampled")

## combine

p_comb_time <- cowplot::plot_grid(
  p_comb_cumsum,
  cowplot::plot_grid(p_span, p_socc, ncol = 2, labels = c("b", "c")), 
  p_samp_yrs,
  nrow = 3, labels = c("", "", "d"))  +
  theme(plot.background = ggplot2::element_rect(fill = "white", colour = "white"))

ggplot2::ggsave("outputs/Fig_5_comb_time.pdf", plot = p_comb_time, width = 8, height = 14, units = "in", dpi = 600)

#### Fig 6 - sampling techniques ####

## stacked bar chart sample technique

ts_samp_tech <- ts %>% 
  dplyr::distinct(ts_id, .keep_all = TRUE) %>%
  dplyr::count(sample_technique, sample_realm) %>% 
  dplyr::filter(sample_technique != "UNKNOWN") %>% 
  tidyr::complete(sample_technique, sample_realm, fill = list(n = NA)) %>%
  dplyr::mutate(sample_technique = stringr::str_to_sentence(stringr::str_replace_all(sample_technique, "_", " "))) %>% 
  # neaten names
  dplyr::mutate(sample_realm = dplyr::case_match(sample_realm,
                                                 "TERRESTRIAL" ~ "Terrestrial", "FRESHWATER" ~ "Freshwater", "TERR_FRESH" ~ "Terrestrial/freshwater")) %>% 
  # as factor
  dplyr::mutate(sample_realm = factor(sample_realm, levels = c("Terrestrial", "Freshwater", "Terrestrial/freshwater")))

ts_samp_tech_sum <- ts_samp_tech %>% 
  dplyr::group_by(sample_technique) %>% 
  dplyr::summarise(sum_n = sum(n, na.rm = TRUE)) %>% 
  dplyr::arrange(sum_n)

ts_samp_tech <- ts_samp_tech %>% 
  dplyr::mutate(sample_technique = factor(sample_technique, levels = ts_samp_tech_sum$sample_technique))

# stacked bar plot
p_stacked_bar <- ggplot(ts_samp_tech, aes(x = sample_technique, y = n)) +
  geom_bar(stat = "identity", aes(fill = sample_realm)) +
  geom_text(data = ts_samp_tech_sum, aes(x = sample_technique, y = sum_n, label = sum_n), position = position_stack(vjust = 1), hjust = -0.1) +
  scale_fill_manual(name = "Realm", values = c("#66c2a5", "#8da0cb", "#fc8d62")) +
  scale_y_continuous(limits = c(0, max(ts_samp_tech_sum$sum_n) * 1.02)) +
  coord_flip() +
  labs(y = "Number of time series") +
  theme(legend.position = "inside",
        legend.position.inside = c(0.6, 0.3),
        legend.title = element_blank(),
        axis.title.y = element_blank(),
        plot.margin = unit(c(0.2, 0.5, 0.2, 0.5), "cm"))  +
  theme(plot.background = ggplot2::element_rect(fill = "white", colour = "white"))

ggplot2::ggsave("outputs/Fig_6_samp_tech.pdf", plot = p_stacked_bar, width = 10, height = 6, units = "in", dpi = 600)

