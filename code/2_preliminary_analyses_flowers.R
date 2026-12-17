load("code/clean_data.RData")
require(dplyr)
require(magrittr)
require(glmmTMB)
require(emmeans)

# TO DO: clean original_plant_id column and merge with hex_codes to get full plant names
# TO DO: correctly propagate flower counts at 258 rows that are neither 0 nor raw flower counts
# TO DO: merge with Kass to remove restoration plots from consideration re: Robin project

# pin log ----
table(data$pin_log$u_c_n)
new_pin <- read.csv("data_raw/pin_log_111626.csv")
colnames(new_pin) <- gsub("pin_log.", "", colnames(new_pin))
new_pin$site[new_pin$site == "SWT-T"] <- "SWF-T"
data$pin_log$site[data$pin_log$site == "SWT-T"] <- "SWF-T"

nrow(new_pin); nrow(data$pin_log) # three more entries
subset(new_pin, !uid %in% data$pin_log$uid)

new_tab <- new_pin$site %>% table %>% as.data.frame  
colnames(new_tab) <- c("site", "new_freq")
old_tab <- table(data$pin_log$site) %>% as.data.frame
colnames(old_tab) <- c("site", "old_freq")
merge(new_tab, old_tab) # checks out.


# wtf is going on with TK/TM. TK should have one extra bee  (& IMW two extra).

# bloom ----
# crude: need to propogate counts from bushes and clean plant id's
temp <- understory_flowers %>% group_by(block, site, plot, quad, date) %>%
  mutate(flowers_per_quaddate = sum(flowers, na.rm=T)) %>%
  ungroup %>%
  group_by(block, site, plot) %>%
  mutate(diversity_per_plot = length(unique(original_plant_id))) %>%
  ungroup %>% group_by(block, site, plot) %>%
  summarise(diversity = mean(diversity_per_plot),
            flowers = mean(flowers_per_quaddate)) %>%
  mutate(label = paste(site, plot, sep="_")) %>%
  left_join(data$pin_log %>%
              mutate(u_c_n = tolower(substr(u_c_n, 1, 1))) %>%
              group_by(block, site, plot) %>%
              summarize(bee_total=n(),
                        bee_netted = sum(u_c_n == "n")))
  
with(temp, plot(diversity, flowers, type="n", log="y", xlab="total floral diversity", ylab="log bloom"))
with(temp, text(diversity, flowers, label))


with(temp, plot(flowers, bee_netted, log="xy"))
summary(temp$bee_netted)

group_by(block, site, plot) %>%
  summarize(flowers = mean(flowers, na.rm=T),
            diversity = mean(diversity, na.rm=T)) %>%
  .[order(.$flowers, decreasing=T), ]



understory_flowers <- data$understory_flowers %>% 
  mutate(jday = as.POSIXlt(date)$yday,
         floral_units_per_branch = as.numeric(floral_units_per_branch),
         
         rule_true0 = case_when(
      
          # first find true 0s
          flowers == 0 & h == "NA" ~ 0, # sets to 0 six rows of LINBEN shrub counts and two "unit == "Flower" rows. leaves: two rows with h, l, w and no flower counts
          is.na(flowers) 
          & !is.na(shrub_count) 
          & shrub_count == 0
          & h == "NA" ~ 0,
          .default = NA
        ),
        
        rule_rawflowers = case_when(
          # next find raw flower counts
          !is.na(flowers)  & flowers > 0 
          & unit != "Cluster" # assumes unit == NA means "Flower"
          & is.na(shrub_count)
          & h == "NA"
          & is.na(floral_units_per_branch) ~ flowers,
          .default = NA
        )
         
  )

# cross-classified (should be 0)
with(understory_flowers, sum(!is.na(rule_true0) & !is.na(rule_rawflowers)))
# unclassified
with(understory_flowers, sum(is.na(rule_true0) & is.na(rule_rawflowers)))
# classified
nrow(understory_flowers) - with(understory_flowers, sum(!is.na(rule_true0) | !is.na(rule_rawflowers)))


look <- subset(understory_flowers, 
               is.na(rule_true0) & is.na(rule_rawflowers)) 
# of remaining unclassified:


# canopy flowers (unscaled)
canopy_flowers <- data$canopy_flowering %>% 
  mutate(jday = as.POSIXlt(date)$yday,
         flowers = case_when(
           bloom_extent == "High" ~ 3, 
           bloom_extent == "Med" ~ 2,
           bloom_extent == "Low" ~ 1,
           bloom_extent == "Na" ~ NA,
           .default = NA
         ),
         flower.p = flowers/3
  )

with(canopy_flowers, plot(jday, flowers))
can.mod <- glmmTMB(flowers ~ poly(jday,2), data = canopy_flowers, family=poisson)
emmeans(can.mod, ~jday, at = list(jday = 100:150), type="response") %>%
  as.data.frame %$% points(jday, rate, type="l")


