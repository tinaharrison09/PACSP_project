# RUNNING QUESTIONS
# where is plot lat/long (ie in Event Tables)? (asked Katie 9/29)
# .kmz lat/longs are unclear re: plot A, B identities (asked Katie 9/29)
# missing netting start, end, and total times for Plots B (Event Tables) (asked Katie 9/29)

# Suggestions for later field seasons: do not rely on hex codes. two issues 
# (1) many codes are very similar, so small letter substitution errors in writing or data entry can ruin what might be a perfectly good ID.
# (2) when only genus ID is known, the natural response is to record genus triplet, maybe combined with "SPP" or "?", but many genera share first three letters and this quickly makes things ambiguous --> more data loss later on.
# mayyyybe ok for trees only since diversity is lower.

# Suggestions for later field seasons: make sure all measurement tools are in one unit (meters or inches or wev). I suspect some errors in unit designations in cwd and they are hard to untangle.


# install.packages("readxl")
library(readxl)
library(magrittr)
library(dplyr)
library(vegan)
library(corrplot)
library(janitor)
library(lubridate)

# Katie notes "Basal Area wasn't finished in the field for all sites in the Finger Lakes (we ran out of time and the trees were going nowhere), so that's still incomplete but the rest should be good to go."
## load data ----

folder <- "data_raw/Data Entry_092526"
files <- list.files(folder)[list.files(folder) != "sample_eventstables"]

data <- lapply(files, function(f) {
  read_excel(paste(folder, f, sep="/")) 
}) 

data$capture_events <- read_excel(paste(folder, "Event Tables.xlsx", sep="/"), sheet="Sheet1")
# work on this, its the equal counterpart to understory bloom counts, I think.
data$shrub_bloom_counts <- read_excel(paste(folder, "Understory Flowers.xlsx", sep="/"), sheet="SHRUB") %>%
  subset(!is.na(Site))

# CHANGE: switched blocks 12, 13 from protocol to match data
site_names <- read.csv("data_raw/site_names_from_protocol.csv") %>%
  mutate(trt_long = trt, trt = substr(trt, 1, 1)) %>% 
  mutate(block = case_when(site %in% c("IMW", "TK") ~ 12,
                           site %in% c("BE", "TM") ~ 13,
                           .default=block))

names(data) <- gsub(" ", "_", files) %>% gsub(".xlsx", "", .) %>% c("capture_events", "shrub_bloom_counts")

# look
lapply(data, dim)
lapply(data, colnames)


## name columns ----
oldnames <- names(data)
newnames <- tolower(oldnames) %>% gsub("_data$", "", .)

### CHANGE colnames to easier handles
names(data) <- newnames
lapply(data, colnames)

data <- lapply(data, function(x) {
  colnames(x) = colnames(x) %>% tolower %>%
    gsub("\\.sp$| sp\\.$| species", "_sp", .) %>%
    gsub(" |\\/", "_", .) %>%
    replace_values(.,
      "unit...7" ~ "unit_1",
      "unit...9" ~ "unit_2",
      "unit...11" ~ "unit_length",
      "unit...14" ~ "unit_middle",
      "inflroescenses" ~ "inflorescenses", 
      "wind_(m_s)" ~ "wind",
      "shade_temp_(℃)" ~ "shade", 
      "date_(round)" ~ "round",
      "pollen_(y_n_?)" ~ "pollen",
      "dbh_(in)" ~ "dbh",
      "collector(s)" ~ "collector",
      "floral_units__branch" ~ "floral_units_per_branch",
      "branches_stem" ~ "branches_per_stem",
      "stems_shrub" ~ "stems_per_shrub",
      "plot_id" ~ "plot",
      "...8" ~ "achieved",
      "tree_sp" ~ "original_plant_id",
      "hex" ~ "original_plant_id",
      "plant_sp" ~ "original_plant_id",
      "y_axis" ~ "point",
      "x_axis" ~ "reading"
    )
  return(x)
        })
#names(data)
# add table name as a column name, for future data manipulation
data <- lapply(1:length(data), function(i) {
  data[[i]]$data_table = newnames[i]
  data[[i]]
})
names(data) <- newnames

#subset(data$shrub_bloom_counts, is.na(site))

data$shrub_bloom_counts$block <- site_names$block[match(data$shrub_bloom_counts$site, site_names$site)]


lapply(data, colnames)
# looks good

# drop a bunch of descriptive first lines
data$basal_area <- subset(data$basal_area, plot != "A or B")
data$understory_flowers <- subset(data$understory_flowers, plot != "A or B")
data$canopy_flowering <- subset(data$canopy_flowering, plot != "A or B")
data$densiometer <- subset(data$densiometer, plot != "A or B")
# drop a bunch of empty rows from pin_log
data$pin_log <- subset(data$pin_log, !is.na(site) & !is.na(round) & !is.na(prelim_bee_id))

# make table-of-tables
newnames

tables <- data.frame(# table = newnames, 
  purpose = c("forest vars",
              "flower vars",
              "forest vars",
              "forest vars",
              "bee effort",
              "bee specs",
              "flower scalars",
              "flower vars",
              "forest vars",
              "bee effort",
              "flower scalars"),
                        rows = do.call(c, lapply(data, nrow)),
                        observation = c(
                          "tree",
                          "tree",
                          "piece of wood",
                          "point",
                          "site visit",
                          "bee",
                          "tree",
                          "quadrat x flower species",
                          "various (preliminary data)",
                          "DROP",
                          "plant"
                        ),
                        spatial_rep = c("slice",
                                         "slice",
                                         "slice",
                                         "point",
                                         "site",
                                         "plot",
                                         NA,
                                         "quadrat",
                                         NA,
                                         "plot", 
                                         NA),
                        temporal_rep = c(NA,
                                         "round",
                                         NA,
                                         NA,
                                         "round",
                                         "round",
                                         NA,
                                         "round",
                                         NA,
                                         "round",
                                         NA),
                        variables = c("plant_species, canopy_class, dbh, s_l_d",
                                      "plant_species, canopy_class, dbh, bloom_extent", 
                                      "volume, decay_class",
                                      "densiometer reading",
                                      "bee sample effort, weather",
                                      "bee id, sample method, plant_species, specimen fate",
                                      "plant_species, dbh, flower counts",
                                      "plant_species, flower counts",
                                      NA,
                                      NA,
                                      "plant_species, flower counts"),
                        notes = c("missing sites BAR, OL, AC, SH, MH, MM",
                                  NA,
                                  "a few likely unit mix-ups",
                                  NA,
                                  "missing plot B information",
                                  NA,
                                  NA,
                                  NA,
                                  "preliminary data for site selection",
                                  "where did this come from?",
                                  NA
                                  )
                        ) %>% arrange(purpose, observation)

# head(data$densiometer)
# tables




## fix plant names ----
## let's do the plant names!
lapply(data, colnames)
# data with plant names
lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% do.call(c, .)

hex_codes <- read.csv("data_clean/hex_codes.csv")


###### make all_plant_dets ----
# now: for each table we want to save original entry as "original ID"
# make a super-list
data$shrub_bloom_counts$notes <- NA
data$pin_log$notes <- NA

all_plant_dets <- data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
                         do.call(c, .)] %>%
  lapply(subset, select=c("original_plant_id", "data_table", "notes")) %>%
  lapply(unique) %>% # only unique combinations
  do.call(rbind, .)

# ok. now we clean original_plant_id as much as possible
# no_genus_det are not clearly resolved to genus, maybe could be rescued
no_genus_det <- c("?", "Acde s", "Ace rub/Carya?", "ACESAC?", "Na", "NA", "Quercus ?", "Carya?", "SASALB ?", "SP1", "Tilia sp.?", "unk")

all_plant_dets$hex <- all_plant_dets$original_plant_id %>% 
  replace_when(. %in% no_genus_det ~ "UNKSPP") %>%
  toupper %>%
  gsub(" ", "", .) %>%
  gsub("\\?$|SP$|NA|UNK|SP2$|SP\\.", "SPP", .) %>%
  gsub("\\.$", "", .) # 
all_plant_dets$hex[which(all_plant_dets$hex=="BETPOP")] <- "BETPAP"

#subset(all_plant_dets, hex == "BETPOP")

all_plant_dets$plant_genus <- hex_codes$plant_genus[match(all_plant_dets$hex, hex_codes$plant_code)]
all_plant_dets$plant_species <- hex_codes$plant_species[match(all_plant_dets$hex, hex_codes$plant_code)]

all_plant_dets %>% subset(is.na(plant_genus)) %>% print(n=nrow(.))

# rescue some genera
all_plant_dets <- all_plant_dets %>% mutate(
  plant_genus = case_when(
    original_plant_id == "Fraxinus sp." ~ "Fraxinus",
    original_plant_id == "Carya sp." ~ "Carya",
    grepl("viol", original_plant_id, ignore.case=T) ~ "Viola",
    grepl("Betua", original_plant_id) ~ "Betula",
    .default = plant_genus
  )
)

hex_codes %>% subset(plant_code %in% grep("^ran", hex_codes$plant_code, ignore.case = T, value=T))
hex_codes %>% subset(plant_code %in% grep("^sam", hex_codes$plant_code, ignore.case = T, value=T))


all_plant_dets %>% subset(is.na(plant_genus)) %>% print(n=nrow(.))
# good enough for now. more might be rescuable.

# let's add plant_genus, plant_species to every table via original_plant_id and data_table

data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] <- data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
                                do.call(c, .)] %>%
  lapply(function(x) {
    get.match = match(paste(x$original_plant_id, x$data_table), paste(all_plant_dets$original_plant_id, all_plant_dets$data_table))
    
    mutate(x, plant_genus = all_plant_dets$plant_genus[get.match],
           plant_species = all_plant_dets$plant_species[get.match],
           original_plant_id = case_when(original_plant_id == "NA" ~ NA,
                                         .default=original_plant_id))})
# close update

# check
data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] %>% lapply(function(x) {mutate(x, plant_genus = case_when(is.na(plant_genus) ~ "NO_ID", .default = plant_genus), original_plant_id = case_when(is.na(original_plant_id) ~ "NO_PLANT", .default = original_plant_id)) %>% group_by(original_plant_id, plant_genus, plant_species) %>% summarise(n()) %>% print(n=nrow(.))})
# looks good. now, find (1) total rows with any plant and (2) total rows with ID'd plant

# ugh-oh, Fraspp --> "Fragaria" tree. yum.
newnames
data$basal_area %>% subset(plant_genus == "Fragaria")
# data$canopy_flowering %>% subset(plant_genus == "Fragaria")
# data$tree_bloom_counts %>% subset(plant_genus == "Fragaria")
# data$vrp %>% subset(plant_genus == "Fragaria")

data$basal_area$plant_genus[data$basal_area$plant_genus == "Fragaria"] <- "Fraxinus" 
# shrub bloom counts looks very limited! what are "evoala" and "samlac"?


# how are no plants or blooms counted?
data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] %>% lapply(function(x) {mutate(x, 
          row_type = case_when(
            !is.na(plant_genus) ~ "GOOD_ID", 
            is.na(plant_genus) & !is.na(original_plant_id) ~ "BAD_ID", 
            is.na(original_plant_id) ~ "NO_PLANT",
            .default = "CHECK"
                              )) %>% subset(select = c(row_type, data_table))}) %>% 
  do.call(rbind, .) %$%
  table(data_table, row_type)

# for each table with a plant ID, classify rows as "good_id", "bad_id", "no_id", and "empty_obs"
# hm, problem: canopy_flowering has good dets with 0 bloom that are, technically, no data.
# but I guess that's not a problem if you're adding 0s.


## table by table ----
#### basal area ----
site_names

colnames(data$basal_area)
apply(data$basal_area, 2, table)
# what are units of dbh? I'm guessing inches.

# are all site-blocks present?
data$basal_area %>% group_by(site, block) %>% summarise(n()) %>%
  merge(site_names, all.x=T, all.y=T) %>% nrow; nrow(site_names)
# great. equivalent:
sum(with(data$basal_area, paste(block, site)) %in% with(site_names, paste(block, site))); nrow(data$basal_area)
# yep.

# rounds are irrelvant for this data.

#### cwd data ----
colnames(data$cwd)
# did the "middle" ever get used?
summary(is.na(data$cwd$middle))
subset(data$cwd, !is.na(middle), select=-c(end_1, unit_1, end_2, unit_2, length, unit_length))
table(data$cwd$notes)
# yes but looks more like notes. so no.

table(data$cwd$unit_1); table(data$cwd$unit_2); table(data$cwd$unit_length)
# put all cwd in units of meters

# NO intermediate stuff should be clean not transformed (?)
# good: basal_area, cwd

#### event_tables ----
table(data$event_tables$bees_collected)
subset(data$event_tables, grepl("\\?", bees_collected))


#### pin_log ----
# FIX u_c_n irregularities
data$pin_log <- mutate(data$pin_log, u_c_n = substr(u_c_n, 1,1)) %>%
  mutate(block = case_when(site %in% c("IMW", "TK") ~ 12,
                           site %in% c("BE", "TM") ~ 13,
                           .default=block)) %>%
  # leap of faith that sites are correct, blocks are not:
  mutate(block = case_when(site == "LA" ~ 2,
                           site == "MC" ~ 5,
                           site == "NG" ~ 4,
                           .default=block))

#subset(data$pin_log, site %in% c("LA", "MC", "NG")) %$% 
#  table(paste(site, plot), block)
# shenanigans!

# vrp
head(data$vrp)
data$vrp$site[data$vrp$site %in% site_names$site_long_name] %>% table
data$vrp$site[!data$vrp$site %in% site_names$site_long_name] %>% table

data$vrp <- mutate(data$vrp, 
  site_long_name = case_when(
    site == "Barnes Road - School house" ~ "Barnes_Schoolyard",
    site == "GoodNow" ~ "oops",
    si))

site_names

## fix dates ----
### CHANGE: many wrong years --> 2026
data[which(!newnames %in% c("pin_log", "capture_events"))] <- 
  lapply(data[which(!newnames %in% c("pin_log", "capture_events"))], 
         function(x) {year(x$date) = 2026; x})

# check that all "date" cells look right
lapply(data, function(x) table(x$date))
lapply(data, function(x) is.POSIXct(x$date))

colnames(data$basal_area)

data[names(data) %in% c("basal_area", "canopy_flowering", "cwd", "densiometer", "understory_flowers")] %>% lapply(function(x) subset(x, select=c("block", "site", "plot", "date", "data_table"))) %>% do.call(rbind, .) %>% group_by(block, site, plot, data_table) %>% summarize(paste(unique(date), collapse=", "))

# now let's make a round look-up
# all site x block x trt units have 1 round associated in event tables
# CHECK THAT ROUNDS ARE MATCHED CORRECTLY WITH DATES
data$event_tables %>% group_by(site, round) %>% summarize(dates = paste(unique(date), sep="; ")) %>% group_by(site) %>% mutate(od = order(dates)-1) %>% ungroup %>% mutate(check = round == od) %>% print(n=nrow(.))

# great. pin-log matches via round so this is done. Now: which other tables have single-dates and which have round-dates:

# ugh before date-matching need to fix site etc. 
lapply(data, function(x) table(x$site))
lapply(data, function(x) table(x$block))
lapply(data, function(x) table(x$plot))


# match event_tables with site_names
data$event_tables %>% group_by(block, site, trt) %>%
  summarize(lat = unique(latitude), lon = unique(longitude)) %>%
  merge(site_names, all.x=T, all.y=T) 
# looks good (since fixing "SWH" --> "SHW")

lapply(data, function(x) sum(!x$site %in% site_names$site))
#lapply(data, function(x) subset(x, !x$site %in% site_names$site))


## fix site names ----
# I think "SHW" got accidentally re-named "SWH" in event tables and pin log.
# exclude vrp because it only has long names
lapply(data, colnames)
data[newnames != "vrp"] <- lapply(data[newnames != "vrp"], function(x) {
  x %>% mutate(site = case_when(block == 7 & site == "SWH" ~ "SHW",
                                .default = site))
})

# are lat longs OK? only one unique lat, long recordeed per site-block in event_tables
data$event_tables %>% group_by(site, block, trt) %>% 
  summarise(n_points = length(unique(paste(latitude, longitude)))) %>%
  print(n=nrow(.))
data$event_tables %>% group_by(site) %>% 
  summarise(n_points = length(unique(paste(latitude, longitude)))) %>%
  print(n=nrow(.))
# so we can safely add to site_names
site_names <- mutate(site_names, 
                     latitude = data$event_tables$latitude[match(site, data$event_tables$site)],
                     longitude = data$event_tables$longitude[match(site, data$event_tables$site)])

# SWT-T --> SWF-T (31 mislabelings)
data$pin_log$site[data$pin_log$site == "SWT-T"] <- "SWF-T"
data$pin_log %>% subset(is.na(prelim_bee_id)) %$% table(block, site)
data$pin_log <- subset(data$pin_log, !is.na(prelim_bee_id))

# now: check that all spatial data matches across the tables
# check block x site combinations are OK
lapply(data, function(x) {
  dat.plot = paste(x$block, x$site)
  sum(dat.plot %in% paste(site_names$block, site_names$site)) %>%
    c(nrow(x), sum(!is.na(x$site)))
})
# something funky in the pin log.

head(data$pin_log)
data$pin_log %>% group_by(block, site, plot) %>% summarise(pins = n()) %>% 
  merge(site_names, all.x=T, all.y=T) %>% arrange(block, site, plot)
# problems! pin_log has no KS in block 11, only MM
# and there are 33 bees in the pin log that dont match with any site_names

subset(data$pin_log, !paste(block, site) %in% with(site_names, paste(block, site))) %$%
  table(site)


# check block x site x plot combinations are OK
lapply(data, colnames)
lapply(data, function(x) {
  if("plot" %in% colnames(x)) {table(x$site, x$plot)}
  else(print("nope"))
})

## merges ----
#write.csv(data$cwd, "cwd.csv")
#write.csv(data$pin_log, "pin_log.csv")


#data = list(cwd=read.csv("cwd.csv"),
#            pin_log=read.csv("pin_log.csv"))

head(data$cwd)
with(data$cwd, table(paste(site, plot), slice))
# BAR A has two slice with a lot of wood and two with 0; I'm guessing there are no true 0s here.
subset(data$cwd, slice == 8)
# I'm going to guess that's a typo and ignore it
summary(data$cwd$volume)
subset(data$cwd, volume < 0.0001)
data$cwd$decay_class <- as.numeric(data$cwd$decay_class)

# total volume of cwd, averaged per slice
# I am assuming there are no implied 0s here.

cwd_plot <- data$cwd %>% group_by(block, site, plot, slice) %>%
  summarize(slice_sum = sum(volume, na.rm=T),
            slice_decay = weighted.mean(decay_class, volume, na.rm=T)) %>%
  group_by(block, site, plot) %>%
  summarize(mean_volume = mean(slice_sum, na.rm=T),
            weighted_mean_decay = weighted.mean(slice_decay, slice_sum, na.rm=T),
            n_slice = n())

cwd_plot %>% apply(2, table)
with(cwd_plot, plot(mean_volume, weighted_mean_decay, log="x"))

# pin log: are there entries with no preliminary IDs?
with(data$pin_log, table(is.na(prelim_bee_id), u_c_n))
# nope! yayayay.
with(data$pin_log, table(round, site))

# very simple, no separation of anything:
bee_plot <- data$pin_log %>% 
  group_by(block, site, plot) %>%
  summarise(total_bees = n())
  

temp <- merge(bee_plot, cwd_plot, all.x=T, all.y=T)
head(temp)
table(temp$site, temp$block)
table(temp$plot)
table(temp$block, temp$plot)

# arrrrgh


## plot summary table ----
# leaves out basal_area bc of missing data
data$canopy_flowering$bloom_extent %>% table
data$canopy_flowering$dbh %>% as.numeric %>% summary
data$canopy_flowering$canopy_class
tables

data$canopy_flowering %>%
  mutate(bloom_extent = case_when(bloom_extent == "High" ~ 3,
                                  bloom_extent == "Med" ~ 2,
                                  bloom_extent == "Low" ~ 1,
                                  .default = NA),
         bloom_extent = as.numeric(bloom_extent),
         dbh = as.numeric(dbh),
         maple_bloom = ifelse(plant_genus == "Acer", bloom_extent, NA),
         maple_dbh = ifelse(plant_genus == "Acer", dbh, NA)) %>%
  group_by(block, site, plot, date) %>% 
    summarise(bloom_ind = sum(10^(bloom_extent - 1)*dbh^2, na.rm=T),
              maple_ind = sum(10^(maple_bloom - 1)*maple_dbh^2, na.rm=T)) %>%
  group_by(block, site, plot) %>%
  summarise(all_bloom = mean(bloom_ind),
            maple_bloom = mean(maple_ind)) -> canopy_bloom_tab

# truncate CWD by min (7.72 cm), max diameters
# actually nm tiny will take care of itself in sum
subset(data$cwd, end_1 > 1|end_2 > 1)
data$cwd %>% 
  # drop unreasonably large logs
  subset(end_1 < 1 & end_2 < 1) %>% 
  mutate(volume = as.numeric(volume),
         decay_class = as.numeric(decay_class)) %>%
  group_by(block, site, plot, slice) %>%
  summarise(tot_vol = sum(volume, na.rm = T),
            decay = weighted.mean(decay_class, volume, na.rm=T)) %>%
  group_by(block, site, plot) %>%
  summarise(cwd_volume = mean(tot_vol, na.rm=T),
            cwd_decay = mean(decay, na.rm=T)) -> cwd_tab

data$densiometer %>% group_by(block, site, plot) %>%
 summarise(densio_mean = mean(reading),
           densio_var = var(reading)) -> densio_tab

data$understory_flowers %>% subset(shrub_count > 0, select=-c(date, original_plant_id)) %>% print(n=nrow(.))

require(vegan)
data$understory_flowers %>% group_by(block, site, plot, quad, date) %>%
  summarise(flowers = sum(flowers, na.rm=T)) %>%
  group_by(block, site, plot) %>%
  summarise(understory_flowers = mean(flowers, na.rm=T)) -> understory_flower_tab

tables
data$vrp$site %>% table
site_names$site_long_name %>% table
data$vrp$block <- site_names$block[match(data$vrp$site, site_names$site_long_name)]
data$vrp %>% subset(select=-c(people, date, original_plant_id))
data$vrp %>% group_by(block, site, plot) %>%
  summarise(max_dbh = max(dbh, na.rm=T),
          snags = max(snags, na.rm = T))

tables
merge(canopy_bloom_tab, cwd_tab, all.x = T, all.y = T) %>%
  merge(densio_tab, all.x = T, all.y = T) %>%
  merge(understory_flower_tab, all.x=T, all.y=T) -> sum_tab



sum_tab$trt = site_names$trt[match(sum_tab$site, site_names$site)]
colnames(sum_tab)[4] <- "canopy_bloom"
sum_tab <- sum_tab[, c(1:3, 11, 4, 10, 6:9)]
colnames(sum_tab)[6] <- "understory_bloom"

par(mfrow=c(2,3))
sapply(c(1:6), function(x) {
  hist(sum_tab[,x+4], main=colnames(sum_tab)[x+4])
})

# transform.
tmp <- sum_tab %>% 
  mutate(canopy_bloom = log(canopy_bloom+1),
         understory_bloom = log(understory_bloom + .01),
         cwd_volume = log(cwd_volume+1),
         densio_mean = log(densio_mean+1),
         densio_var = log(densio_var+1))
        
sapply(c(1:6), function(x) {
  hist(tmp[,x+4], main=colnames(tmp)[x+4])
})

vc_table <- function(y, dat) {
  m  <- lmer(y ~ 1 + (1 | block) + (1 | site), data = dat, REML = TRUE)
  vc <- as.data.frame(VarCorr(m))
  v  <- setNames(vc$vcov, vc$grp)   # pair, site, Residual
  round(100 * v / sum(v), 1)
}
require(lme4)
covs <- colnames(tmp[5:10])

tmp[[covs[6]]]


res  <- t(sapply(covs, function(v) vc_table(tmp[[v]], tmp)))

res  # rows = covariates; columns = pair, site, plot (Residual)
                          
res[, c("block", "site", "Residual")]  
i=6
covs[[i]]
m1 <- lmer(tmp[[covs[[i]]]] ~ trt + (1 | block) + (1 | site), data = tmp, REML = TRUE)
m0 <- lmer(tmp[[covs[[i]]]] ~ 1 + (1 | block) + (1 | site), data = tmp, REML = TRUE)
anova(m0, m1)

with(tmp, plot(densio_mean ~ factor(trt)))

par(mfrow=c(1,1))
tmp %$% my.dotplot(paste(trt, plot), densio_mean, block, ylab="densio_mean", col_grp=trt)
as.numeric(as.factor(tmp$trt)) %>% cbind(tmp$trt)
# complex is black, simple is red
tmp %>% mutate(trt = factor(paste(trt, plot, sep=""))  %$% my.dotplot(factor(paste(trt, plot, sep=""), levels=c("CA", "CB", "SA", "SB")), understory_bloom, block, ylab="understory_bloom", col_grp=trt)



my.dotplot <- function(x1, y, group, ylab, col_grp) {
  x = as.numeric(x1)
  y = as.numeric(y)
  group = as.factor(group)
  x_jitter = x + runif(length(x), -0.25, .25)
  col_grp = as.numeric(as.factor(col_grp))
  
  plot(x_jitter, y, xaxt="n", 
       xlim=c(min(x_jitter)-.25, max(x_jitter)+.25),
       xlab="",
       ylab=ylab, type = "n")
  
  tapply(1:length(x), group, function(n) {
    points(x_jitter[n], y[n], type="b")
  })
  
  
  mtext(levels(as.factor(x1)), at = 1:4)
  
}

# RUNNING QUESTIONS
# where is plot lat/long (ie in Event Tables)? (asked Katie 9/29)
# .kmz lat/longs are unclear re: plot A, B identities (asked Katie 9/29)
# missing netting start, end, and total times for Plots B (Event Tables) (asked Katie 9/29)

# Suggestions for later field seasons: DO NOT rely on hex codes. two issues 
# (1) many codes are very similar, so small letter substitution errors in writing or data entry can ruin what might be a perfectly good ID.
# (2) when only genus ID is known, the natural response is to record genus triplet, maybe combined with "SPP" or "?", but many genera share first three letters and this quickly makes things ambiguous --> more data loss later on.
# mayyyybe ok for trees only since diversity is lower.
# watch: FRASPP can be Fragaria (strawberry) or Fraxinus (ash).



# install.packages("readxl")
library(readxl)
library(magrittr)
library(dplyr)
library(vegan)
library(corrplot)
library(janitor)
library(lubridate)

# Katie notes "Basal Area wasn't finished in the field for all sites in the Finger Lakes (we ran out of time and the trees were going nowhere), so that's still incomplete but the rest should be good to go."
## load data ----

folder <- "Data Entry_092526"
files <- list.files(folder)[list.files(folder) != "sample_eventstables"]

data <- lapply(files, function(f) {
  read_excel(paste(folder, f, sep="/")) 
}) 

data$capture_events <- read_excel(paste(folder, "Event Tables.xlsx", sep="/"), sheet="Sheet1")
# work on this, its the equal counterpart to understory bloom counts, I think.
data$shrub_bloom_counts <- read_excel(paste(folder, "Understory Flowers.xlsx", sep="/"), sheet="SHRUB") %>%
  subset(!is.na(Site))

# CHANGE: switched blocks 12, 13 from protocol to match data
site_names <- read.csv("site_names_from_protocol.csv") %>%
  mutate(trt_long = trt, trt = substr(trt, 1, 1)) %>% 
  mutate(block = case_when(site %in% c("IMW", "TK") ~ 12,
                           site %in% c("BE", "TM") ~ 13,
                           .default=block))

names(data) <- gsub(" ", "_", files) %>% gsub(".xlsx", "", .) %>% c("capture_events", "shrub_bloom_counts")

# look
lapply(data, dim)
lapply(data, colnames)


## name columns ----
oldnames <- names(data)
newnames <- tolower(oldnames) %>% gsub("_data$", "", .)

### CHANGE colnames to easier handles
names(data) <- newnames
lapply(data, colnames)

data <- lapply(data, function(x) {
  colnames(x) = colnames(x) %>% tolower %>%
    gsub("\\.sp$| sp\\.$| species", "_sp", .) %>%
    gsub(" |\\/", "_", .) %>%
    replace_values(.,
      "unit...7" ~ "unit_1",
      "unit...9" ~ "unit_2",
      "unit...11" ~ "unit_length",
      "unit...14" ~ "unit_middle",
      "inflroescenses" ~ "inflorescenses", 
      "wind_(m_s)" ~ "wind",
      "shade_temp_(℃)" ~ "shade", 
      "date_(round)" ~ "round",
      "pollen_(y_n_?)" ~ "pollen",
      "dbh_(in)" ~ "dbh",
      "collector(s)" ~ "collector",
      "floral_units__branch" ~ "floral_units_per_branch",
      "branches_stem" ~ "branches_per_stem",
      "stems_shrub" ~ "stems_per_shrub",
      "plot_id" ~ "plot",
      "...8" ~ "achieved",
      "tree_sp" ~ "original_plant_id",
      "hex" ~ "original_plant_id",
      "plant_sp" ~ "original_plant_id"
      
    )
  return(x)
        })
#names(data)
# add table name as a column name, for future data manipulation
data <- lapply(1:length(data), function(i) {
  data[[i]]$data_table = newnames[i]
  data[[i]]
})
names(data) <- newnames

#subset(data$shrub_bloom_counts, is.na(site))

data$shrub_bloom_counts$block <- site_names$block[match(data$shrub_bloom_counts$site, site_names$site)]


lapply(data, colnames)
# looks good

# drop a bunch of descriptive first lines
data$basal_area <- subset(data$basal_area, plot != "A or B")
data$understory_flowers <- subset(data$understory_flowers, plot != "A or B")
data$canopy_flowering <- subset(data$canopy_flowering, plot != "A or B")
data$densiometer <- subset(data$densiometer, plot != "A or B")


### CELL CHECKS
## fix dates ----
### CHANGE: many wrong years --> 2026
data[which(!newnames %in% c("pin_log", "capture_events"))] <- 
  lapply(data[which(!newnames %in% c("pin_log", "capture_events"))], 
                                             function(x) {year(x$date) = 2026; x})

# check that all "date" cells look right
lapply(data, function(x) table(x$date))
lapply(data, function(x) is.POSIXct(x$date))

colnames(data$basal_area)

data[names(data) %in% c("basal_area", "canopy_flowering", "cwd", "densiometer", "understory_flowers")] %>% lapply(function(x) subset(x, select=c("block", "site", "plot", "date", "data_table"))) %>% do.call(rbind, .) %>% group_by(block, site, plot, data_table) %>% summarize(paste(unique(date), collapse=", "))

# now let's make a round look-up
# all site x block x trt units have 1 round associated in event tables
# CHECK THAT ROUNDS ARE MATCHED CORRECTLY WITH DATES
data$event_tables %>% group_by(site, round) %>% summarize(dates = paste(unique(date), sep="; ")) %>% group_by(site) %>% mutate(od = order(dates)-1) %>% ungroup %>% mutate(check = round == od) %>% print(n=nrow(.))

# great. pin-log matches via round so this is done. Now: which other tables have single-dates and which have round-dates:

# ugh before date-matching need to fix site etc. 
lapply(data, function(x) table(x$site))
lapply(data, function(x) table(x$block))
lapply(data, function(x) table(x$plot))


# match event_tables with site_names
data$event_tables %>% group_by(block, site, trt) %>%
  summarize(lat = unique(latitude), lon = unique(longitude)) %>%
  merge(site_names, all.x=T, all.y=T) 
# looks good (since fixing "SWH" --> "SHW")

lapply(data, function(x) sum(!x$site %in% site_names$site))
#lapply(data, function(x) subset(x, !x$site %in% site_names$site))


## fix site names ----
# I think "SHW" got accidentally re-named "SWH" in event tables and pin log.
# exclude vrp because it only has long names
lapply(data, colnames)
data[newnames != "vrp"] <- lapply(data[newnames != "vrp"], function(x) {
  x %>% mutate(site = case_when(block == 7 & site == "SWH" ~ "SHW",
                                .default = site))
})

# are lat longs OK? only one unique lat, long recordeed per site-block in event_tables
data$event_tables %>% group_by(site, block, trt) %>% 
  summarise(n_points = length(unique(paste(latitude, longitude)))) %>%
  print(n=nrow(.))
data$event_tables %>% group_by(site) %>% 
  summarise(n_points = length(unique(paste(latitude, longitude)))) %>%
  print(n=nrow(.))
# so we can safely add to site_names
site_names <- mutate(site_names, 
                     latitude = data$event_tables$latitude[match(site, data$event_tables$site)],
                     longitude = data$event_tables$longitude[match(site, data$event_tables$site)])

# SWT-T --> SWF-T (31 mislabelings)
data$pin_log$site[data$pin_log$site == "SWT-T"] <- "SWF-T"


# now: check that all spatial data matches across the tables
# check block x site combinations are OK
lapply(data, function(x) {
  dat.plot = paste(x$block, x$site)
  sum(dat.plot %in% paste(site_names$block, site_names$site)) %>%
    c(nrow(x), sum(!is.na(x$site)))
  })
# something funky in the pin log.


# leave for now.

# check block x site x plot combinations are OK
lapply(data, colnames)
lapply(data, function(x) {
  if("plot" %in% colnames(x)) {table(x$site, x$plot)}
  else(print("nope"))
  })

## fix plant names ----
## let's do the plant names!
lapply(data, colnames)
# data with plant names
lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% do.call(c, .)

# from "make hex_codes"
hex_codes <- read.csv("clean_data/1_plant_names.csv")

###### make all_plant_dets ----
# now: for each table we want to save original entry as "original ID"
# make a super-list
data$shrub_bloom_counts$notes <- NA
data$pin_log$notes <- NA

all_plant_dets <- data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
                         do.call(c, .)] %>%
  lapply(subset, select=c("original_plant_id", "data_table", "notes")) %>%
  lapply(unique) %>% # only unique combinations
  do.call(rbind, .)

# ok. now we clean original_plant_id as much as possible
# no_genus_det are not clearly resolved to genus, maybe could be rescued
no_genus_det <- c("?", "Acde s", "Ace rub/Carya?", "ACESAC?", "Na", "NA", "Quercus ?", "Carya?", "SASALB ?", "SP1", "Tilia sp.?", "unk")

all_plant_dets$hex <- all_plant_dets$original_plant_id %>% 
  replace_when(. %in% no_genus_det ~ "UNKSPP") %>%
  toupper %>%
  gsub(" ", "", .) %>%
  gsub("\\?$|SP$|NA|UNK|SP2$|SP\\.", "SPP", .) %>%
  gsub("\\.$", "", .) # 
all_plant_dets$hex[which(all_plant_dets$hex=="BETPOP")] <- "BETPAP"

#subset(all_plant_dets, hex == "BETPOP")

all_plant_dets$plant_genus <- hex_codes$plant_genus[match(all_plant_dets$hex, hex_codes$plant_code)]
all_plant_dets$plant_species <- hex_codes$plant_species[match(all_plant_dets$hex, hex_codes$plant_code)]

all_plant_dets %>% subset(is.na(plant_genus)) %>% print(n=nrow(.))

# rescue some genera
all_plant_dets <- all_plant_dets %>% mutate(
  plant_genus = case_when(
    original_plant_id == "Fraxinus sp." ~ "Fraxinus",
    original_plant_id == "Carya sp." ~ "Carya",
    grepl("viol", original_plant_id, ignore.case=T) ~ "Viola",
    grepl("Betua", original_plant_id) ~ "Betula",
    .default = plant_genus
  )
)

hex_codes %>% subset(plant_code %in% grep("^ran", hex_codes$plant_code, ignore.case = T, value=T))
hex_codes %>% subset(plant_code %in% grep("^sam", hex_codes$plant_code, ignore.case = T, value=T))


?grep

all_plant_dets %>% subset(is.na(plant_genus)) %>% print(n=nrow(.))
# good enough for now. more might be rescuable.

# let's add plant_genus, plant_species to every table via original_plant_id and data_table

data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] <- data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
                                do.call(c, .)] %>%
  lapply(function(x) {
    get.match = match(paste(x$original_plant_id, x$data_table), paste(all_plant_dets$original_plant_id, all_plant_dets$data_table))
    
    mutate(x, plant_genus = all_plant_dets$plant_genus[get.match],
           plant_species = all_plant_dets$plant_species[get.match],
           original_plant_id = case_when(original_plant_id == "NA" ~ NA,
                                         .default=original_plant_id))})
# close update

# check
data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] %>% lapply(function(x) {mutate(x, plant_genus = case_when(is.na(plant_genus) ~ "NO_ID", .default = plant_genus), original_plant_id = case_when(is.na(original_plant_id) ~ "NO_PLANT", .default = original_plant_id)) %>% group_by(original_plant_id, plant_genus, plant_species) %>% summarise(n()) %>% print(n=nrow(.))})
# looks good. now, find (1) total rows with any plant and (2) total rows with ID'd plant

# ugh-oh, Fraspp --> "Fragaria" tree. yum.
newnames
data$basal_area %>% subset(plant_genus == "Fragaria")
# data$canopy_flowering %>% subset(plant_genus == "Fragaria")
# data$tree_bloom_counts %>% subset(plant_genus == "Fragaria")
# data$vrp %>% subset(plant_genus == "Fragaria")

data$basal_area$plant_genus[data$basal_area$plant_genus == "Fragaria"] <- "Fraxinus" 
# shrub bloom counts looks very limited! what are "evoala" and "samlac"?


# how are no plants or blooms counted?
data[lapply(data, function(x) {"original_plant_id" %in% colnames(x)}) %>% 
       do.call(c, .)] %>% lapply(function(x) {mutate(x, 
          row_type = case_when(
            !is.na(plant_genus) ~ "GOOD_ID", 
            is.na(plant_genus) & !is.na(original_plant_id) ~ "BAD_ID", 
            is.na(original_plant_id) ~ "NO_PLANT",
            .default = "CHECK"
                              )) %>% subset(select = c(row_type, data_table))}) %>% 
  do.call(rbind, .) %$%
  table(data_table, row_type)

# for each table with a plant ID, classify rows as "good_id", "bad_id", "no_id", and "empty_obs"
# hm, problem: canopy_flowering has good dets with 0 bloom that are, technically, no data.
# but I guess that's not a problem if you're adding 0s.

# are these true? -- no. basal_area is snags

# all basal_area is a tree, with or without ID
data$basal_area <- data$basal_area %>% mutate(
  row_type = case_when(
    !is.na(plant_genus) ~ "good_id",
    is.na(plant_genus) & !is.na(original_plant_id) ~ "bad_id",
    is.na(plant_genus) & is.na(original_plant_id) ~ "no_id",
    .default="oops"
  )
) 

with(data$basal_area, table(row_type))
summary(data$basal_area$dbh)
unique(data$basal_area$s_l_d)
subset(data$basal_area, is.na(dbh))
subset(data$basal_area, s_l_d == "NA") %$% table(site)
# tempted to say these species IDs must belong to living trees but wev.


# canopy_flowering?
# good_id, bad_id, no_id, empty_obs doesnt work bc there are "good id" with 0 bloom
# hm. 
data$canopy_flowering <- data$canopy_flowering %>% mutate(
  bloom_extent = case_when(bloom_extent == "Na" ~ NA, .default = bloom_extent),
  row_type = case_when(
    !is.na(plant_genus) ~ "good_id",
    is.na(plant_genus) & is.na(bloom_extent) ~ "empty_obs",
    # bad 
    is.na(plant_genus) & !is.na(bloom_extent) ~ "no_id",
    .default="oops"
  )
) 

with(data$basal_area, table(row_type))

data$canopy_flowering %>% subset(is.na(plant_genus) & dbh<0.1) %$% table(bloom_extent)

data$canopy_flowering %>% subset(is.na(plant_genus) & is.na(bloom_extent)) %$% table(bloom_extent)


data$canopy_flowering %>% subset(is.na(original_plant_id) & dbh>0.1) %$% notes
data$canopy_flowering %>% subset(!is.na(original_plant_id) & dbh<0.1) %$% table(bloom_extent)
table(data$canopy_flowering$bloom_extent)

data$canopy_flowering <- data$canopy_flowering %>%
  mutate(row_type = case_when(
    is.na(original_plant_id) & dbh<0.1 ~ "no_bloom",
    is.na(original_plant_id) & dbh>=0.1 & bloom_extent != "Low" ~ "no_bloom",
    is.na(original_plant_id) & dbh>=0.1 & bloom_extent == "Low" ~ "no_ID",
    
    ))




## all block analysis: table by table ----


#### cwd data ----
colnames(data$cwd)
# did the "middle" ever get used?
summary(is.na(data$cwd$middle))
subset(data$cwd, !is.na(middle), select=-c(end_1, unit_1, end_2, unit_2, length, unit_length))
table(data$cwd$notes)
# yes but looks more like notes. so no.

table(data$cwd$unit_1); table(data$cwd$unit_2); table(data$cwd$unit_length)
# put all cwd in units of meters
# TO DO check plausible numbers.
data$cwd <- data$cwd %>%
  mutate(
    # first rescue notes from "middle"
    notes = case_when(!is.na(middle) ~ middle, .default = notes),
    
    # now get everything into units of meters
    end_1 = case_when(unit_1 == "Inches" ~ end_1*0.0254,
                     unit_1 == "Meters" ~ end_1),
    unit_1 = "Meters",
    end_2 = case_when(unit_2 == "Inches" ~ end_2*0.0254,
                     unit_2 == "Meters" ~ end_2),
    unit_2 = "Meters",
    length = case_when(unit_length == "Inches" ~ length*0.0254,
                    unit_length == "Meters" ~ length),
    unit_length = "Meters",
    
    # calculate volume
    mean_diameter = (end_1 + end_2) / 2,
    volume = (pi*(mean_diameter^2)*length)/(4)
  ) %>% 
  subset(select=-c(unit_1, unit_2, unit_length, middle, unit_middle))

# good: basal_area, cwd

#### event_tables ----
table(data$event_tables$bees_collected)
subset(data$event_tables, grepl("\\?", bees_collected))


#### pin_log ----
# FIX u_c_n irregularities
data$pin_log <- mutate(data$pin_log, u_c_n = substr(u_c_n, 1,1))
head(data$pin_log)


apply(data$pin_log, 2, table)

## merges ----
head(data$cwd)
with(data$cwd, table(paste(site, plot), slice))
# BAR A has two slice with a lot of wood and two with 0; I'm guessing there are no true 0s here.
subset(data$cwd, slice == 8)
# I'm going to guess that's a typo and ignore it
summary(data$cwd$volume)
subset(cwd, volume < 0.00005)
data$cwd$decay_class <- as.numeric(data$cwd$decay_class)

# total volume of cwd, averaged per slice
# I am assuming there are no implied 0s here.

cwd_plot <- data$cwd %>% group_by(block, site, plot, slice) %>%
  summarize(slice_sum = sum(volume, na.rm=T),
            slice_decay = weighted.mean(decay_class, volume, na.rm=T)) %>%
  group_by(block, site, plot) %>%
  summarize(mean_volume = mean(slice_sum, na.rm=T),
            weighted_mean_decay = weighted.mean(slice_decay, slice_sum, na.rm=T),
            n_slice = n())

cwd_plot %>% apply(2, table)
cwd_plot$mean_volume


# are nets achieved 
data$capture_events$trap <- data$capture_events$trap %>% tolower %>% gsub("s$", "", .) %>% gsub(" ", "_", .) #%>% table
data$capture_events$achieved <- data$capture_events$achieved %>% tolower

data$capture_events %>% subset(trap == "net") %>% 
  group_by(block, site, round) %>% 
  summarize(A_net = paste(achieved[plot=="A"], collapse=", "),
            B_net = paste(achieved[plot=="B"], collapse=", "))


# AB: understory_flowers, pin_log, densiometer, cwd, canopy_flowering, basal_area
# no AB: tree_bloom_counts, event_tables, 
# ABCD (!): vrp; many sites with only A

# this is that pick-one-tree-count-all-flowers 
data$tree_bloom_counts %$% table(round, site)

## sub block analysis ----
#### basal area ----
colnames(data$basal_area)
apply(data$basal_area, 2, table)
# what are units of dbh?


## WRITE CSVs ----
sapply(1:length(data), function(x) {write.csv(data[x], file = paste("clean_data/", newnames[x], ".csv", sep=""))})


write.csv(site_names, "clean_data/1_site_names.csv")
write.csv(hex_codes, "clean_data/1_plant_names.csv")
write.csv(tables, "clean_data/1_table_names.csv")

###### make hex_codes ----
# sigh! let's find a lookup table.
hex_codes <- read_excel(paste(folder, "Understory Flowers.xlsx", sep="/"), sheet="PLANT SP") %>%
  .[,1:3] 
# STUFF MISSING FROM HEX CODES
#subset(hex_codes, plant_genus == "viola")

hex_codes <- hex_codes %>% 
  mutate(plant_species = tolower(plant_species),
         plant_species = case_when(
           plant_species == "grandentata" ~ "grandidentata",
           plant_genus == "Anemonoides nemorosa" ~ "nemorosa",
           plant_genus == "Betula" & plant_species == "papyifera" ~ "papyrifera",
           plant_genus == "Claytonia" & plant_species == "virginiana" ~ "virginica",
           plant_genus == "Fraxinus" & plant_species == "pennsylvania" ~ "pennsylvanica",
           plant_code == "PILCAE" ~ "caespitosum",
           plant_genus == "Rubus" & plant_species == "alleghaniensis" ~ "allegheniensis",
           plant_code == "VIOMIN" ~ "minuscula",
           plant_code == "TIASTO" ~ "cordifolia",
           plant_species == "spp" ~ NA,
           .default = plant_species),
         
         
         plant_genus = case_when(plant_genus=="TrillIum" ~ "Trillium",
                                 plant_genus == "Allaria" ~ "Alliaria",
                                 plant_genus == "Anemonoides" & plant_species == "quinquefolia" ~ "Anemone",
                                 plant_genus == "Triarella" ~ "Tiarella",
                                 plant_genus == "viola" ~ "Viola",
                                 plant_genus == "Anemonoides nemorosa" ~ "Anemone",
                                 plant_genus == "Epigea" ~ "Epigaea",
                                 plant_genus == "Melamphyrum" ~ "Melampyrum",
                                 plant_genus == "Paragonum" ~ "Parogonum",
                                 plant_code == "PILCAE" ~ "Hieracium",
                                 plant_genus == "Polygaloides" ~ "Polygala",
                                 plant_genus == "Lysimachia" & plant_species == "borealis" ~ "Trientalis",
                                 .default = plant_genus),
         plant_code = case_when(plant_code == "FAGGAR" ~ "FAGGRA",
                                .default = plant_code)) %>%
  add_row(plant_code = "TILAME", plant_genus = "Tilia", plant_species = "americana") %>%
  add_row(plant_code = "PINSTR", plant_genus = "Pinus", plant_species = "strobus") %>%
  add_row(plant_code = "TSUCAN", plant_genus = "Tsuga", plant_species = "canadensis") %>%
  add_row(plant_code = "BETNIG", plant_genus = "Betula", plant_species = "nigra") %>%
  add_row(plant_code = "CELOCC", plant_genus = "Celtis", plant_species = "occidentalis") %>%
  add_row(plant_code = "ACESPP", plant_genus = "Acer", plant_species = NA)


# check:
table(hex_codes$plant_code) %>% c %>% (function(x) x[x != 1])
# ughhhh two rows called "CARSPP"
subset(hex_codes, plant_code == "CARSPP")
subset(hex_codes, plant_code == "BETPAP")
subset(all_plant_dets, grepl("^car", original_plant_id, ignore.case=T))

# one is a sedge, one is a shrub. so, must know growth form to disambiguate, arrghhhhh.
# let's get rid of one so match is unambiguous
hex_codes <- subset(hex_codes, paste(plant_code, plant_genus) != "CARSPP Carex") %>% unique %>% arrange(plant_code)

hex_codes %>% print(n=nrow(.))
# noooooo the hex code doesn't work when species aren't defined. 
# for example: 
# Veronica & Veratrum are both "VERSPP", 
# Polygaloides & Polygonatum are both "POLSPP",
# Medicago & Medeola are both "MEDSPP"

# get taxonomic stuff at this point I think.
# there are a couple genus with no species (Crataegus, Lonicera)

library(taxize)

fams <- lapply(1:nrow(hex_codes), function(i) {
  species = hex_codes$plant_species[i]
  genus = hex_codes$plant_genus[i]
  
  plant = ifelse(is.na(species), genus, paste(genus, species))
  
  tab = classification(plant, db = "itis")
  tab
})

length(fams)
dim(hex_codes)

hex_codes$plant_family <- lapply(1:length(fams), function(x) {
  if(is.null(dim(fams[[x]][[1]]))) {c(name="oops", rank="oops", id="oops")}
  else {
    tab = fams[[x]][[1]]
    tab[tab$rank == "family", ]
  }
}
) %>% 
  lapply(function(x) {
    ifelse(nrow(x) == 0, "oops", x$name)
  }) %>% lapply(function(x) {ifelse(is.logical(x), "oops", x)}) %>% do.call(c, .) %>% gsub("oops", "", .)

hex_codes$itis_name <- lapply(1:length(fams), function(x) {
  if(is.null(dim(fams[[x]][[1]]))) {c(name="oops", rank="oops", id="oops")}
  else {
    tab = fams[[x]][[1]]
    tab[tab$rank == "species", ]
  }
}
) %>% 
  lapply(function(x) {
    ifelse(nrow(x) == 0, "oops", x$name)
  }) %>% lapply(function(x) {ifelse(is.logical(x), "oops", x)}) %>% do.call(c, .) %>% gsub("oops", "", .)

hex_codes$itis_spp <- gsub("^[A-Z|a-z]* ", "", hex_codes$itis_name)
subset(hex_codes, plant_species != itis_spp)
# update a few more
hex_codes$plant_genus[hex_codes$plant_code == "PARCIL"] <- "Polygonum"
hex_codes$plant_family[hex_codes$plant_code == "PARCIL"] <- "Polygonaceae"
hex_codes$plant_species[hex_codes$plant_species == 
                          "nigra ssp. canadensis"] <- "nigra"
hex_codes$plant_family[hex_codes$plant_code == "VIOMIN"] <- "Violaceae"
#classification("Polygonum cilinode", db = "itis")
#lapply(fams, names)
#fams[[21]]
subset(hex_codes, plant_family == "")

subset(hex_codes, plant_genus == "Viola")

hex_codes$plant_family[hex_codes$plant_code == "FRAALN"] <- "Rhamnaceae"
hex_codes$plant_family[hex_codes$plant_genus == "Hepatica"] <- "Ranunculaceae"
hex_codes$plant_family[hex_codes$plant_genus == "Viola"] <- "Violaceae"


hex_codes %>% print(n=nrow(.))

# ahhhhh I want native status!

itis_native(get_tsn("Polygonum cilinode"))
itis_native(get_tsn("Viola fimbriatula"))


native <- lapply(1:nrow(hex_codes), function(i) {
  species = hex_codes$plant_species[i] %>% 
    gsub("ciliinode", "cilinode", .)
  genus = hex_codes$plant_genus[i]
  
  plant = ifelse(is.na(species), genus, paste(genus, species)) %>%
    gsub("Viola minuscula", "Viola pallens", .)
  
  tab = itis_native(get_tsn(plant))
  tab
})


hex_codes$native <- lapply(1:length(native), function(x) {
  if(nrow(native[[x]])==0) {c(origin = "oops")}
  else {
    tab = native[[x]]
    tab[tab$jurisdictionvalue == "Continental US", 2]
  }
}
) %>% do.call(c, .) %>% do.call(c, .) %>% gsub("oops", "", .)
table(hex_codes$native)
hex_codes %>% subset(native == "")
hex_codes %>% subset(native == "Native & Introduced", select=itis_name)

# all the genus-only's are appropriately blank
hex_codes %>% subset(native == "" & !is.na(plant_species))

hex_codes <- mutate(hex_codes, native = case_when(
  itis_name == "Hepatica acutiloba" ~ "Native",
  itis_name == "Hepatica americana" ~ "Native",
  itis_name == "Viola eriocarpa" ~ "Native",
  itis_name == "Viola fimbriatula" ~ "Native",
  plant_genus == "Viola" & plant_species == "minuscula" ~ "Native",
  itis_name == "Viola septentrionalis" ~ "Native",
  .default = native
))

table(hex_codes$native)

hex_codes <- subset(hex_codes, select=-c(itis_name, itis_spp))

# looking for:
# basal_area$tree_sp: "PINSTR", "FRAGRA", "CARPLA", "CARGLA", "BETPOP"
# canopy$flowering$tree_sp: "CARCOR"


## below is chaos ----









# very few net specimens (124) 
head(data$pin_log)
data$pin_log$hex %>% table # very few!
data$pin_log$u_c_n %>% table # very few!
sum(!is.na(data$pin_log$hex))

with(data$pin_log, table(site, round))






# site "SWH" event_tables (trt=="C", round == 0-5), canopy_flowering date==2026-04-07, both plots, tree_bloom_counts date == 2026-05-15... maybe fix via lat/long
# site "SWT-T" in pin log (31 rows)
data$pin_log %>% (function(x) subset(x, !x$site %in% site_names$site)) %$% table(site) # only SWT-T

# idk what vrp is yet...
data$vrp %>% (function(x) subset(x, !x$site %in% site_names$site)) %$% unique(site) # only SWT-T

# note there's a bunch of NA sites etc. bees
subset(data$pin_log, is.na(site))




# END OF SEASON 
# Question: what does note "still workshopping row E" mean in densiometer data?
# DROP FIRST ROW
data$densiometer <- subset(data$densiometer, !(plot=="A or B"), 
                           select=-still_workshopping_row_e) %>%
  rename(point = y_axis, reading = x_axis)

# confirm all data is present
data$densiometer %>% group_by(block, site, plot) %>% 
  summarise(dates = paste(unique(date), sep="; "), 
            n_points = length(unique(point)),
            n = n(),
            readings = paste(reading, collapse=",")) -> check.dense
check.dense %>% print(n=nrow(.))
check.dense$date = as.POSIXct(check.dense$dates, tz="UTC")
sum(is.na(data$densiometer$reading))
# wow cool. no missing data.

as.POSIXct(check.dense$dates, tz="UTC") %in% data$event_tables$date

check.dense.2 <- merge(check.dense, data$event_tables, all.x=T)


# data$VRP_Data # 423 rows of individual tree identifications and measurements
# data$Event_Tables # 143 rows of site-block
# need some study design variables
basal_area <- data$Basal_Area[-1,] %>% mutate(tree_gen = substr(Tree.sp, 1, 3))
cwd <- data$CWD %>% 
  rename(end1 = 'End 1', end1_unit = Unit...7,
         end2 = 'End 2', end2_unit = Unit...9,
         len=Length, len_unit = Unit...11,
         decay = 'Decay Class') %>% 
  mutate(
    end1 = case_when(end1_unit == "Inches" ~ end1*0.0254,
                     end1_unit == "Meters" ~ end1),
    end2 = case_when(end2_unit == "Inches" ~ end2*0.0254,
                     end2_unit == "Meters" ~ end2),
    len = case_when(len_unit == "Inches" ~ len*0.0254,
                    len_unit == "Meters" ~ len),
    volume = (len*mean(c(end1, end2))^2)/(4*pi)
    )

bee_samp <- data$Event_Tables

# ok. now calculate 1. total volume and 2. volume-weighted decay
# 2. per slice; note there's different numbers of slices per block-site-plot
cwd.plot <- cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sum.volume = sum(volume, na.rm=T), wm.decay = weighted.mean(as.numeric(decay), volume, na.rm=T)) %>% 
  group_by(Block, Site, Plot) %>% summarize(mean.volume = mean(sum.volume, na.rm=T), mean.decay= mean(wm.decay, na.rm=T))

basal.plot <- basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(stems = n(), mean.dbh = mean(DBH, na.rm=T), p.sugar = sum(Tree.sp == "Ace sac")/stems, size.div = diversity(DBH, "invsimp")/stems, spp.div = diversity(table(Tree.sp[!is.na(Tree.sp)]))) %>% 
  group_by(Block, Site, Plot) %>% 
  summarize(stems = mean(stems, na.rm=T), mean.dbh=mean(mean.dbh, na.rm=T), p.sugar = mean(p.sugar, na.rm=T), size.div = mean(size.div, na.rm=T), spp.div = mean(spp.div, na.rm=T))


my.dotplot <- function(x, y, group, ylab) {
  x = as.numeric(as.factor(x))
  y = as.numeric(y)
  group = as.factor(group)
  x_jitter = x + runif(length(x), -0.25, .25)

  plot(x_jitter, y, xaxt="n", 
       xlim=c(min(x_jitter)-.25, max(x_jitter)+.25),
       xlab="",
       ylab=ylab)
  
  tapply(1:length(x), group, function(i) {
    segments(x_jitter[i[1]], y[i[1]],
             x_jitter[i[2]], y[i[2]])
  })
  
  mtext(c("A", "B"), side=1, at=unique(x))
  
}

length(unique(cwd.plot$Block))

cwd.plot %$% my.dotplot(Plot, mean.volume, Site, ylab="cwd total volume (m3)")
cwd.plot %$% my.dotplot(Plot, mean.decay, Site, ylab="mean decay")
basal.plot %$% my.dotplot(Plot, stems, Site, ylab="tree density")
basal.plot %$% my.dotplot(Plot, spp.div, Site, ylab="tree spp diversity")
basal.plot %$% my.dotplot(Plot, mean.dbh, Site, ylab="tree dbh mean")
basal.plot %$% my.dotplot(Plot, size.div, Site, ylab="tree dbh evenness")
basal.plot %$% my.dotplot(Plot, p.sugar, Site, ylab="proportion sugar maple")

plot_data <- merge(cwd.plot, basal.plot)
corrplot(cor(plot_data[,-c(1:3)]), type='upper')
# not many surprises here: stems are negatively correlated with dbh, higher proportion of sugar maple has fewer larger trees and (naturally) much lower species diversity.


cwd.slice <- cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sum.volume = sum(volume, na.rm=T), wm.decay = weighted.mean(as.numeric(decay), volume, na.rm=T), log.sum.volume = log(sum.volume+0.01)) %>% as.data.frame

basal.slice <- basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(stems = n(), mean.dbh = mean(DBH, na.rm=T), p.sugar = sum(Tree.sp == "Ace sac")/stems, even.dbh = diversity(DBH, "invsimp")/stems, log.spp.div = (diversity(table(Tree.sp[!is.na(Tree.sp)]))+1) %>% log) %>% 
  mutate(Slice = case_when(Slice == "22.0" ~ "2.0", 
                           .default = Slice) %>% as.numeric) %>% 
  as.data.frame

# hist((basal.slice$log.pn.sugar)) # none of these are terrible
# str(basal.slice)
data.slice <- merge(cwd.slice, basal.slice)

vars <- c("wm.decay", "log.sum.volume", "stems", "mean.dbh", "p.sugar", "even.dbh", "log.spp.div")

par(mfrow=c(2,4))
sapply(vars, function(v) hist(data.slice[[v]], main=v))
sapply(vars, function(v) summary(data.slice[[v]]))

# take p.sugar with salty salt

library(lme4)
get_varcomp <- function(v, data) {
  data$y <- data[[v]]
  m <- lmer(y ~ 1 + (1 | Block/Site/Plot), data = data, REML = TRUE)
  vc <- as.data.frame(VarCorr(m))
  out <- vc$vcov / sum(vc$vcov)  # proportion of total variance at each level
names(out) <- vc$grp
c(out, isSingular(m))
  }

#get_varcomp("log.sum.volume", cwd.slice)
tab <- sapply(vars, get_varcomp, data=data.slice) %>% t %>% round(2) %>% as.data.frame %>% rename(Transect = Residual, isSingular = V5)
tab


canopy_flower <- data$Canopy_Flowering_Data
densiometer <- data$Densiometer
tree_bloom_count <- data$Tree_Bloom_Counts
understory_flower <- data$Understory_Flowers
vpr <- data$VRP_Data

# I think all these tables have the same structure just different rows. NO TEMPORAL STRUCTURE.
basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(trees = n(), visits = length(unique(Date))) %>% print(n=161)
cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sticks = n(), visits = length(unique(Date))) %>% print(n=202)


basal_summary <- basal_area %>% group_by(Date, Block, Site, Plot, Slice) %>% summarize(trees = n())


table(basal_summary$Site)
table()
# not sure how vpr fits
vpr

# bloom and canopy HAS TEMPORAL STRUCTURE
densiometer %>% group_by(Block, Site, Plot) %>% summarize(trees = n(), visits = length(unique(Date))) %>% print(n=161)




vrp <- data$VRP_Data %>% mutate(block = data$Event_Tables$block[match(data$VRP_Data$Site, data$Event_Tables$site)])
by_plot <- subset(data$VRP_Data, 'Tree ID' == 0)
by_tree <- subset(data$VRP_Data, 'Tree ID' > 0)

data$VRP_Data %>% group_by(Site, Pl)


# study design: 13 blocks of 2 sites each, "C" or "S"
data$Event_Tables %>% group_by(block) %>% summarize(sites = length(unique(site)), trt=length(unique(trt)))
13*2
data$Event_Tables %>% group_by(block, trt) %>% summarize(rounds = length(unique(round))) %$% summary(rounds)
# mostly 6 rounds; some 5 or 4



# are nets achieved 
data$capture_events$trap <- data$capture_events$trap %>% tolower %>% gsub("s$", "", .) %>% gsub(" ", "_", .) #%>% table
data$capture_events$achieved <- data$capture_events$achieved %>% tolower

data$capture_events %>% subset(trap == "net") %>% 
  group_by(block, site, round) %>% 
  summarize(A_net = paste(achieved[plot=="A"], collapse=", "),
            B_net = paste(achieved[plot=="B"], collapse=", "))


# AB: understory_flowers, pin_log, densiometer, cwd, canopy_flowering, basal_area
# no AB: tree_bloom_counts, event_tables, 
# ABCD (!): vrp; many sites with only A

# this is that pick-one-tree-count-all-flowers 
data$tree_bloom_counts %$% table(round, site)

## below is chaos ----









# very few net specimens (124) 
head(data$pin_log)
data$pin_log$hex %>% table # very few!
data$pin_log$u_c_n %>% table # very few!
sum(!is.na(data$pin_log$hex))

with(data$pin_log, table(site, round))






# site "SWH" event_tables (trt=="C", round == 0-5), canopy_flowering date==2026-04-07, both plots, tree_bloom_counts date == 2026-05-15... maybe fix via lat/long
# site "SWT-T" in pin log (31 rows)
data$pin_log %>% (function(x) subset(x, !x$site %in% site_names$site)) %$% table(site) # only SWT-T

# idk what vrp is yet...
data$vrp %>% (function(x) subset(x, !x$site %in% site_names$site)) %$% unique(site) # only SWT-T

# note there's a bunch of NA sites etc. bees
subset(data$pin_log, is.na(site))




# END OF SEASON 
# Question: what does note "still workshopping row E" mean in densiometer data?
# DROP FIRST ROW
data$densiometer <- subset(data$densiometer, !(plot=="A or B"), 
                           select=-still_workshopping_row_e) %>%
  rename(point = y_axis, reading = x_axis)

# confirm all data is present
data$densiometer %>% group_by(block, site, plot) %>% 
  summarise(dates = paste(unique(date), sep="; "), 
            n_points = length(unique(point)),
            n = n(),
            readings = paste(reading, collapse=",")) -> check.dense
check.dense %>% print(n=nrow(.))
check.dense$date = as.POSIXct(check.dense$dates, tz="UTC")
sum(is.na(data$densiometer$reading))
# wow cool. no missing data.

as.POSIXct(check.dense$dates, tz="UTC") %in% data$event_tables$date

check.dense.2 <- merge(check.dense, data$event_tables, all.x=T)


# data$VRP_Data # 423 rows of individual tree identifications and measurements
# data$Event_Tables # 143 rows of site-block
# need some study design variables
basal_area <- data$Basal_Area[-1,] %>% mutate(tree_gen = substr(Tree.sp, 1, 3))
cwd <- data$CWD %>% 
  rename(end1 = 'End 1', end1_unit = Unit...7,
         end2 = 'End 2', end2_unit = Unit...9,
         len=Length, len_unit = Unit...11,
         decay = 'Decay Class') %>% 
  mutate(
    end1 = case_when(end1_unit == "Inches" ~ end1*0.0254,
                     end1_unit == "Meters" ~ end1),
    end2 = case_when(end2_unit == "Inches" ~ end2*0.0254,
                     end2_unit == "Meters" ~ end2),
    len = case_when(len_unit == "Inches" ~ len*0.0254,
                    len_unit == "Meters" ~ len),
    volume = (len*mean(c(end1, end2))^2)/(4*pi)
    )

bee_samp <- data$Event_Tables

# ok. now calculate 1. total volume and 2. volume-weighted decay
# 2. per slice; note there's different numbers of slices per block-site-plot
cwd.plot <- cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sum.volume = sum(volume, na.rm=T), wm.decay = weighted.mean(as.numeric(decay), volume, na.rm=T)) %>% 
  group_by(Block, Site, Plot) %>% summarize(mean.volume = mean(sum.volume, na.rm=T), mean.decay= mean(wm.decay, na.rm=T))

basal.plot <- basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(stems = n(), mean.dbh = mean(DBH, na.rm=T), p.sugar = sum(Tree.sp == "Ace sac")/stems, size.div = diversity(DBH, "invsimp")/stems, spp.div = diversity(table(Tree.sp[!is.na(Tree.sp)]))) %>% 
  group_by(Block, Site, Plot) %>% 
  summarize(stems = mean(stems, na.rm=T), mean.dbh=mean(mean.dbh, na.rm=T), p.sugar = mean(p.sugar, na.rm=T), size.div = mean(size.div, na.rm=T), spp.div = mean(spp.div, na.rm=T))


my.dotplot <- function(x, y, group, ylab) {
  x = as.numeric(as.factor(x))
  y = as.numeric(y)
  group = as.factor(group)
  x_jitter = x + runif(length(x), -0.25, .25)

  plot(x_jitter, y, xaxt="n", 
       xlim=c(min(x_jitter)-.25, max(x_jitter)+.25),
       xlab="",
       ylab=ylab)
  
  tapply(1:length(x), group, function(i) {
    segments(x_jitter[i[1]], y[i[1]],
             x_jitter[i[2]], y[i[2]])
  })
  
  mtext(c("A", "B"), side=1, at=unique(x))
  
}

length(unique(cwd.plot$Block))

cwd.plot %$% my.dotplot(Plot, mean.volume, Site, ylab="cwd total volume (m3)")
cwd.plot %$% my.dotplot(Plot, mean.decay, Site, ylab="mean decay")
basal.plot %$% my.dotplot(Plot, stems, Site, ylab="tree density")
basal.plot %$% my.dotplot(Plot, spp.div, Site, ylab="tree spp diversity")
basal.plot %$% my.dotplot(Plot, mean.dbh, Site, ylab="tree dbh mean")
basal.plot %$% my.dotplot(Plot, size.div, Site, ylab="tree dbh evenness")
basal.plot %$% my.dotplot(Plot, p.sugar, Site, ylab="proportion sugar maple")

plot_data <- merge(cwd.plot, basal.plot)
corrplot(cor(plot_data[,-c(1:3)]), type='upper')
# not many surprises here: stems are negatively correlated with dbh, higher proportion of sugar maple has fewer larger trees and (naturally) much lower species diversity.


cwd.slice <- cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sum.volume = sum(volume, na.rm=T), wm.decay = weighted.mean(as.numeric(decay), volume, na.rm=T), log.sum.volume = log(sum.volume+0.01)) %>% as.data.frame

basal.slice <- basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(stems = n(), mean.dbh = mean(DBH, na.rm=T), p.sugar = sum(Tree.sp == "Ace sac")/stems, even.dbh = diversity(DBH, "invsimp")/stems, log.spp.div = (diversity(table(Tree.sp[!is.na(Tree.sp)]))+1) %>% log) %>% 
  mutate(Slice = case_when(Slice == "22.0" ~ "2.0", 
                           .default = Slice) %>% as.numeric) %>% 
  as.data.frame

# hist((basal.slice$log.pn.sugar)) # none of these are terrible
# str(basal.slice)
data.slice <- merge(cwd.slice, basal.slice)

vars <- c("wm.decay", "log.sum.volume", "stems", "mean.dbh", "p.sugar", "even.dbh", "log.spp.div")

par(mfrow=c(2,4))
sapply(vars, function(v) hist(data.slice[[v]], main=v))
sapply(vars, function(v) summary(data.slice[[v]]))

# take p.sugar with salty salt

library(lme4)
get_varcomp <- function(v, data) {
  data$y <- data[[v]]
  m <- lmer(y ~ 1 + (1 | Block/Site/Plot), data = data, REML = TRUE)
  vc <- as.data.frame(VarCorr(m))
  out <- vc$vcov / sum(vc$vcov)  # proportion of total variance at each level
names(out) <- vc$grp
c(out, isSingular(m))
  }

#get_varcomp("log.sum.volume", cwd.slice)
tab <- sapply(vars, get_varcomp, data=data.slice) %>% t %>% round(2) %>% as.data.frame %>% rename(Transect = Residual, isSingular = V5)
tab


canopy_flower <- data$Canopy_Flowering_Data
densiometer <- data$Densiometer
tree_bloom_count <- data$Tree_Bloom_Counts
understory_flower <- data$Understory_Flowers
vpr <- data$VRP_Data

# I think all these tables have the same structure just different rows. NO TEMPORAL STRUCTURE.
basal_area %>% group_by(Block, Site, Plot, Slice) %>% summarize(trees = n(), visits = length(unique(Date))) %>% print(n=161)
cwd %>% group_by(Block, Site, Plot, Slice) %>% summarize(sticks = n(), visits = length(unique(Date))) %>% print(n=202)


basal_summary <- basal_area %>% group_by(Date, Block, Site, Plot, Slice) %>% summarize(trees = n())


table(basal_summary$Site)
table()
# not sure how vpr fits
vpr

# bloom and canopy HAS TEMPORAL STRUCTURE
densiometer %>% group_by(Block, Site, Plot) %>% summarize(trees = n(), visits = length(unique(Date))) %>% print(n=161)




vrp <- data$VRP_Data %>% mutate(block = data$Event_Tables$block[match(data$VRP_Data$Site, data$Event_Tables$site)])
by_plot <- subset(data$VRP_Data, 'Tree ID' == 0)
by_tree <- subset(data$VRP_Data, 'Tree ID' > 0)

data$VRP_Data %>% group_by(Site, Pl)


# study design: 13 blocks of 2 sites each, "C" or "S"
data$Event_Tables %>% group_by(block) %>% summarize(sites = length(unique(site)), trt=length(unique(trt)))
13*2
data$Event_Tables %>% group_by(block, trt) %>% summarize(rounds = length(unique(round))) %$% summary(rounds)
# mostly 6 rounds; some 5 or 4

# save clean outputs ----
save(data, tables, file = "clean_data.RData")

