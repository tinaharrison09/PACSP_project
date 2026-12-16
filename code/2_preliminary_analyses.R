load("code/clean_data.RData")
kass <- read.csv("data_raw/coords _ plots_KRU - coords.csv.csv")
kass$planted <- ifelse(kass$Planting_Kass == kass$Plot, "yes", "no")
kass$Acronym %>% unique %>% (function(x) {x[!x %in% site_names$site]})
site_names$site[!site_names$site %in% kass$Acronym]
# ugh a planted site with no match in site_names, "Calder Center" in Hudson Valley
# Kass: not a formal replicate, something opportunistic
site_names %>% nrow # 26 sites, 13 site pairs
length(unique(kass$Acronym)) # arrrrgh 27!
data$pin_log$site %>% table

plot_names <- site_names %>% 
  mutate(plot="A") %>% 
  rbind(mutate(site_names, plot="B")) %>%
  arrange(block, trt, plot) %>%
  left_join((subset(kass, select = c(Acronym, Plot, lat, long, planted)) %>%
              rename(site = Acronym, plot = Plot)), by = c("site", "plot"))

with(plot_names, table(trt, plot))

with(plot_names, table(paste(block, trt), planted))
# arrrrgh. 5 simple, 7 complex


subset(kass, select=-c(lat, long))
chao <- function(x) {
  f1 = sum(x==1)
  f2 = sum(x==2)
  n = sum(x)
  1 - (f1/n)*((n - 1)*f1/((n - 1)*f1 + (2*f2)))
}

simple_complex_concept <- data.frame(
  criterion = c("tree spp diversity",
                "vertical canopy",
                "horizontal canopy",
                "basal area",
                "CWD"),
  simple = c("low", "single", "homogeneous", "few large", "low"),
  complex = c("high", "layered", "gappy", "more large", "high"),
  where = c("basal_area", "basal_area", "densiometer", "basal_area", "cwd")
) %>% arrange(where)

# clean data ----
#### clean basal area ----
basal_area <- data$basal_area %>% mutate(
  trt = site_names$trt[match(.$site, site_names$site)],
  region = site_names$region[match(.$site, site_names$site)],
  slice = case_when(slice == "22.0" ~ "2.0", # TYPO?
                    .default = slice))
# subset(basal_area, site=="LA" & plot=="B" & grepl("2", slice))

#### clean densiometer ----
densiometer <- data$densiometer %>% mutate(trt = site_names$trt[match(.$site, site_names$site)], region = site_names$region[match(.$site, site_names$site)],
)

#### clean cwd ----
cwd <- data$cwd %>%
  mutate(
    # first rescue notes from "middle"
    notes = case_when(!is.na(middle) ~ middle, .default = notes),
    # next make character NA's into real NAs
    decay_class = case_when(decay_class == "NA" ~ NA, .default = decay_class),
    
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
  subset(select=-c(unit_1, unit_2, unit_length, middle, unit_middle)) %>% mutate(trt = site_names$trt[match(.$site, site_names$site)], region = site_names$region[match(.$site, site_names$site)],
)

###### cwd unit errors----
# PROBLEM cwd has unit errors, inferred from pieces of wood with unreasonably massive diameters (egregiously like, 4 meters, but also a lot of > .5 meters which seem unlikely).
# crude fix: ignore everything over some threshold. the maximum living wood diameter in basal area is 38 cm. 45 cm was used to indicate large trees in Hanle et al. 2020. For now I will safely exclude everything with diameter over 1 m. But note there is no obvious natural break afaikt, and I really have no idea how many real big logs I'm excluding vs fake big logs I'm including....
max(basal_area$dbh, na.rm=T)
cwd.diam.thrld <- 1 # meters
cwd.lnth.thrld <- 30 # Kass recommended
# I'm going to assume that the pieces were present... so, let's assign those piece the mean volume of all within-threshold pieces, within a plot.
# look at excludes
drop.diam <- subset(cwd, end_1 >= cwd.diam.thrld | 
                      end_2 >= cwd.diam.thrld)
drop.lnth <- subset(cwd, length >= cwd.lnth.thrld)

rbind(mutate(drop.diam, drop.reason = "diameter > 1m"),
      mutate(drop.lnth, drop.reason = "length > 30m")) %>%
  write.csv("check_large_cwd.csv")
nrow(drop.diam) + nrow(drop.lnth)

# change volumes of very large pieces to average volume for plot
cwd <- cwd %>% 
  mutate(thrld = ifelse(end_1 < cwd.diam.thrld & end_2 < cwd.diam.thrld & length < cwd.lnth.thrld, 1, 0)) %>% 
  group_by(block, site, plot) %>% 
  mutate(plot_mean_vol = mean(volume[thrld == 1], na.rm=T)) %>%
  ungroup %>% 
  mutate(volume = case_when(thrld == 0 ~ plot_mean_vol, .default = volume))

sum(cwd$thrld == 0)
cwd$volume %>% summary
cwd$volume %>% .[order(., decreasing=T)] %>% .[1:10]
subset(cwd, volume > 5, select = c(block, site, plot, slice, end_1, end_2, length, decay_class, notes, volume, thrld))
# check is.na
# arrrrrgh
subset(cwd, is.na(cwd$decay_class))
table(cwd$decay_class)

cwd$trt <- factor(cwd$trt, levels=c("S", "C")) 
cwd$decay_class <- factor(cwd$decay_class) %>% droplevels 

###### cwd site/slice errors----
table(cwd$slice); sum(is.na(cwd$slice))
subset(cwd, slice == 8)
# I'm just gonna assume this was supposed to be a "3"
cwd$slice[cwd$slice == 8] <- 3

# first check that all slices are present
cwd %>% group_by(block, site, plot) %>% summarize(length(unique(slice))) %>% print(n=nrow(.))
# awwww carp. LA, IMW, BAR are missing slices, SHW-B has extra slice
subset(cwd, site %in% c("LA", "IMW", "BAR")) %>% group_by(site, plot) %>% summarize(cwd_slices = paste(unique(slice), collapse=",")) %>% merge(
  subset(basal_area, site %in% c("LA", "IMW", "BAR")) %>% group_by(site, plot) %>% summarize(basal_slices = paste(unique(as.numeric(slice)), collapse=",")), all.x=T)
# were there very low counts at these plots indicating likely 0 values
cwd %>% group_by(site, plot, slice) %>% 
  summarise(vol = sum(volume, na.rm=T)) -> temp
hist(temp$vol, breaks=20)
subset(temp, site %in% c("LA", "IMW")) %$% abline(v=vol)
# possible but not certain.
subset(cwd, site %in% c("LA", "IMW", "BAR")) %$% table(notes)
# blah! solution: sum within slices and average.

# there are real 0s too!
cwd %>% group_by(block, site,trt, plot, slice) %>% summarise(vol=sum(volume)) %>% subset(vol<0.01)
subset(cwd, site=="CM1" & plot=="B" & slice == 4)
subset(cwd, site=="CM2" & plot=="A" & slice == 4)

#### clean bee data ----
names(data)
# event tables has the dates, pin log has individual bees
unique(data$event_tables$site)[!unique(data$event_tables$site) %in% site_names$site]
data$event_tables %$% table(date, round) # no overlapping date ranges across rounds
# date/round/site combinations are always unique, ie one round at a site never extended over two days
data$event_tables %$% table(paste(date, round, site)) %>% as.numeric %>% summary

event_tables <- mutate(data$event_tables, ifelse(site == "SWH", "SHW", site))

# pin log: are there entries with no preliminary IDs?
# sum(!is.na(data$pin_log$prelim_bee_id)); nrow(data$pin_log)
# check for empty rows:
# subset(data$pin_log, is.na(prelim_bee_id)) %$% table(site)
# check bad site names
# unique(data$pin_log$site)[!unique(data$pin_log$site) %in% site_names$site]
# check bad dates - oh! these must come from event_table? sigh.
table(data$pin_log$round)

head(data$event_tables)

mutate(data$pin_log, u_c_n = substr(u_c_n, 1, 1)) %$% table(is.na(prelim_bee_id), u_c_n)
pin_log <- mutate(data$pin_log, 
       u_c_n = substr(u_c_n, 1, 1),
       site = ifelse(site == "SWT-T", "SWF-T", site),
       date = event_tables$date[match(paste(site, round), paste(event_tables$site, event_tables$round))],
       trt = site_names$trt[match(site, site_names$site)], 
       region = site_names$region[match(site, site_names$site)])





# plot-level summaries ----
## basal_by_plot ----
basal_by_plot <- basal_area %>% 
  subset(!block %in% c(9,11)) %>% # drop blocks unbalanced by missing data
  mutate(
    plant_species = ifelse(!is.na(plant_genus) & plant_genus == "Fraxinus", "sp.", plant_species),
    tree_gs = ifelse(is.na(plant_genus)|is.na(plant_species),
                     NA, paste(plant_genus, plant_species)) ,
    canopy_num = as.numeric(factor(canopy_class,
                                   levels=c("Canopy", "Subcanopy", "Understory"))),
    ba = pi*(dbh/2)^2) %>%
  group_by(region, block, site, trt, plot) %>% 
  summarize(tree_div = exp(diversity(table(tree_gs), "shannon")),
            coverage = chao(table(tree_gs)),
            n_slice = length(unique(slice)),
            n_trees = n(),
            
            canopy1 = diversity(table(canopy_class[!is.na(canopy_class)])),
            canopy2 = weighted.mean(canopy_num[!is.na(ba)], ba[!is.na(ba)], na.rm=T), # higher values mean more understory
            
            basal_area = sum(ba, na.rm=T),
            
            basal_gini = Gini(ba, corr=TRUE, na.rm=T),
            
            basal_large = sum(ba[dbh>20], na.rm=T)/basal_area,
            
            p.sugar.stem = sum(tree_gs == "Acer saccharum",na.rm=T)/n_trees,
            p.sugar.area = sum(ba[tree_gs == "Acer saccharum"], na.rm=T)/basal_area,
            
            p.snags.stem = sum(s_l_d == "Snag", na.rm=T)/n_trees, # I judge the "NA"'s are likely living, given almost all of them are at two plots from sites that otherwise have typical living/snag balance.
            p.snags.area = sum(ba[s_l_d == "Snag"], na.rm=T)/basal_area
  ) %>%
  mutate(trt = factor(trt, levels=c("S", "C")),
         block = factor(block),
         site = factor(site),
         plot = factor(plot),
         region = factor(region))
# thank goodness there are perfectly balanced slices in this data, so we don't have to worry about calculating plot-level (or site-level) diversity re: sampling effort
# coverage will be degenerate in very very low diversity forests.
# head(basal_by_plot)
# basal_by_plot %>% apply(2, function(x) sum(is.na(x)))


## densio_by_plot ----
# head(densiometer)
# four readings from each point... I will average ALL
densio_by_plot <- densiometer %>% group_by(block, site, trt, plot, region) %>%
  summarise(densio_mean = mean(reading),
            densio_cv = sd(reading)/densio_mean,
            densio_n = n()) %>%
  mutate(trt = factor(trt, levels=c("S", "C")),
         block = factor(block),
         site = factor(site),
         plot = factor(plot),
         region = factor(region))
# densio_by_plot$densio_n # gorgeous

## cwd_by_plot ----
# main response: sum cwd, mean decay
# alt responses: size distribution of cwd, sum within decay classes
# trouble: size distribution (e.g. concentration of cwd mass in large pieces) is probably biologically relevant but would be sensitive to the measurement errors I suspect in the cwd data, I'm already applying a threshold rule to exclude the biggest woods. I think only sums and means would work.
# because some plots have missing slices and I don't know if they're 0s, I'll average summed cwd by slice. this might also help smooth over remnant errors.
cwd_by_plot <- cwd %>% mutate(decay_class = as.numeric(decay_class)) %>%
  group_by(region, block, site, trt, plot, slice) %>% 
  summarise(total_volume = sum(volume),
            mean_decay = weighted.mean(decay_class, volume, na.rm=T),
            p_squish = sum(volume[decay_class > 3], na.rm=T)/sum(volume[!is.na(decay_class)])) %>% 
  group_by(region, block, site, trt, plot) %>%
  summarise(cwd_volume = mean(total_volume),
            cwd_decay = mean(mean_decay, na.rm=T),
            cwd_squish = mean(p_squish, na.rm=T)) %>%
  mutate(trt = factor(trt, levels=c("S", "C")),
         block = factor(block),
         site = factor(site),
         plot = factor(plot),
         region = factor(region))

# head(cwd_by_plot)

## forest_by_plot ----
# let's just deal with the subset data. the code will match the complete data.
forest_by_plot <- left_join(basal_by_plot,
                            densio_by_plot,
                            by=c("region", "block", "site", "trt", "plot")) %>% left_join(cwd_by_plot, by=c("region", "block", "site", "trt", "plot")) %>% droplevels

nrow(forest_by_plot) == nrow(basal_by_plot) # confirms no row multiplication from joins
summary(forest_by_plot$cwd_squish)          # confirms no Inf or unexpected NaN
colSums(is.na(forest_by_plot))              # checks missingness per summary column

## bees_by_plot ----
head(pin_log)
table(pin_log$trt)
bees_by_plot <- pin_log %>% group_by(region, block, site, trt, plot) %>% summarise(bees = n(),
        canopy_bees = sum(u_c_n == "C"),
                          under_bees = bees - canopy_bees                                                                           ) %>% 
  mutate(trt = factor(trt, levels=c("S", "C")),
         block = factor(block),
         site = factor(site),
         plot = factor(plot),
         region = factor(region),
         trt2 = as.numeric(trt)-1)

with(forest_by_plot, plot(bees ~ trt))
str(bees_by_plot)

treeonly.mod <- glmmTMB(log_tree_div ~ trt2 + (1|block) + (1|site),
                   family=gaussian, data=forest_by_plot)
AIC(bee.mod)
plot(simulateResiduals(bee.mod))
summary(treeonly.mod)
confint(bee.mod) %>% exp
emmeans(bee.mod, ~trt2, type="response")

library(dplyr)
forest_by_plot <- forest_by_plot %>%
  group_by(block) %>%
  mutate(td_block = mean(log_tree_div),
         td_within = log_tree_div - td_block) %>%
  ungroup()

glmmTMB(bees ~ trt2 + td_within + td_block + (1|block),
        family = nbinom2, data = forest_by_plot)

bees_by_plot <- pin_log %>% mutate(is.canopy=ifelse(u_c_n == "C", "canopy", "understory")) %>% group_by(region, block, site, trt, plot, date, round, is.canopy) %>% summarise(bees = n()) %>%
  mutate(trt = factor(trt, levels=c("S", "C")),
         block = factor(block),
         site = factor(site),
         plot = factor(plot),
         region = factor(region),
         is.canopy = factor(is.canopy),
         jday = as.POSIXlt(date)$yday) %>% 
  group_by(region, round) %>% mutate(mean_jday = mean(jday, na.rm=T)) %>% ungroup %>% mutate(jday = ifelse(is.na(jday), mean_jday, jday))

subset(bees_by_plot, is.na(date))


bee.mod <- glmmTMB(bees ~ is.canopy*poly(jday,2) + (1|block) + (1|site),
                   family=nbinom2, data=bees_by_plot)
AIC(bee.mod) # AIC does not support trt in model at all.
plot(simulateResiduals(bee.mod))
summary(bee.mod)
require(scales)
with(bees_by_plot, plot(bees ~ jday, col=ifelse(trt=="S", "gray", "black"), pch=19))
emm <- emmeans(bee.mod, ~trt*jday, at = list(jday=100:150), type="response") %>% as.data.frame
emm[emm$trt == "S", ] %$% {
  polygon(c(jday, rev(jday)), c(asymp.LCL, rev(asymp.UCL)),
          border=NA, col=alpha("lightgray", .4))
  points(jday, response, type="l", lwd=2, col="gray")
}
emm[emm$trt == "C", ] %$% {
  polygon(c(jday, rev(jday)), c(asymp.LCL, rev(asymp.UCL)),
          border=NA, col=alpha("darkgray", .4))
  points(jday, response, type="l", lwd=2, col="black")
}
legend("topright", c("Simple Forest", "Complex Forest"),
       border="white", pch=19, col=c("gray", "black"))

with(bees_by_plot, plot(canopy_bees, under_bees,
                       col= ifelse(trt=="S", "gray", "black"), pch=19))

with(bees_by_plot, plot(bees ~ jday, col=ifelse(is.canopy=="canopy", "green", "darkblue"), pch=19))
emm <- emmeans(bee.mod, ~is.canopy*jday, at = list(jday=100:150), type="response") %>% as.data.frame
emm[emm$is.canopy == "canopy", ] %$% {
  polygon(c(jday, rev(jday)), c(asymp.LCL, rev(asymp.UCL)),
          border=NA, col=alpha("green", .4))
  points(jday, response, type="l", lwd=2, col="green")
}
emm[emm$is.canopy == "understory", ] %$% {
  polygon(c(jday, rev(jday)), c(asymp.LCL, rev(asymp.UCL)),
          border=NA, col=alpha("darkblue", .4))
  points(jday, response, type="l", lwd=2, col="darkblue")
}
legend("topright", c("Understory (pan + net)", "Canopy (vane traps)"),
       border="white", pch=19, col=c("darkblue", "green"))

site_names

# bees + covariates on subset of 9 sites
forest_by_plot <- mutate(forest_by_plot, bees = bees_by_plot$bees[match(paste(site, plot), paste(bees_by_plot$site, bees_by_plot$plot))]) %>% mutate(trt2 = as.numeric(trt)-1, log_tree_div = log(tree_div))
head(forest_by_plot)

forest_by_plot$trt

with(forest_by_plot, plot(bees ~ tree_div, pch=19, col=ifelse(trt=="S", "gray", "black"), log="x"))

bee.mod <- glmmTMB(bees ~ log_tree_div + trt + (1|block) + (1|site),
        family=nbinom2, data=forest_by_plot)
summary(bee.mod)
AIC(bee.mod) # AIC supports no interaction

with(forest_by_plot, plot(bees ~ tree_div, pch=19, col=ifelse(trt=="S", "gray", "black"), log="x"))
emmeans(bee.mod, ~ trt*log_tree_div, at=list(log_tree_div = log(c(1:6))), type="response") %>% as.data.frame -> emm
subset(emm, trt=="S") %$% {
  polygon(c(exp(log_tree_div), rev(exp(log_tree_div))), c(asymp.LCL, rev(asymp.UCL)), border=NA, col=alpha("gray", .4))
  points(exp(log_tree_div), response, type="l", lwd=2, col="gray")}
subset(emm, trt=="C") %$% {
  polygon(c(exp(log_tree_div), rev(exp(log_tree_div))), c(asymp.LCL, rev(asymp.UCL)), border=NA, col=alpha("black", .4))
  points(exp(log_tree_div), response, type="l", lwd=2, col="black")}
legend("topright", c("Simple Forest", "Complex Forest"),
       border="white", pch=19, col=c("gray", "black"))


head(forest_by_plot)

# analysis ----
## transformation ----
forest_vars <- forest_by_plot[,!colnames(forest_by_plot) %in% c("region", "block", "site", "trt", "plot", "coverage", "n_slice", "n_trees", "basal_large", "p.sugar.stem", "p.snags.stem", "densio_n")]

colnames(forest_vars)

par(mfrow=c(3,4))
sapply(1:ncol(forest_vars), function(k) hist(forest_vars[[k]], main=colnames(forest_vars)[k]))

transformation <- c("log", "", "log", "log", "", "logit", "logit", "log", "", "log", "", "logit")
                         
colnames(forest_vars) %>%
  cbind(transformation)
forest_vars_transformed <- matrix(NA, nrow=nrow(forest_vars), ncol=ncol(forest_vars))
colnames(forest_vars_transformed) = paste(transformation, colnames(forest_vars), sep="_")

for(k in 1:ncol(forest_vars)) {
  y = forest_vars[[k]]
  
  if(transformation[k] == "log") {yt = log(y)}
  if(transformation[k] == "logit") {yt = qlogis(pmin(pmax(y, 0.001), 0.999))}
  if(transformation[k] == "") {yt = y}
  else y = NA
  forest_vars_transformed[,k] = yt
  }
  
par(mfrow=c(3,4))
sapply(1:ncol(forest_vars_transformed), function(k) hist(forest_vars_transformed[,k], main=colnames(forest_vars_transformed)[k]))

## single var models ----
head(forest_vars_transformed)

single.mods <- apply(forest_vars_transformed, 2, function(y) {
  lmer(y ~ trt 
       + (1|block) 
       + (1|site)
       , 
       data = forest_by_plot, REML=T)
})

lapply(single.mods, function(mod) plot(simulateResiduals(mod)))
lapply(single.mods, summary)
require(lmerTest)
# for no region interaction
#lapply(single.mods, drop1, test="Chisq")

lapply(single.mods, summary)$logit_p.sugar.area



# log tree_div, logit canopy1, basal_gini, logit p.sugar.area, log densio_var
#### variance table ----
get_varcomp <- function(m) {
  X <- model.matrix(m); b <- fixef(m)
  fv <- function(pat) {
    i <- grepl(pat, names(b))
    if (!any(i)) return(0)
    var(drop(X[, i, drop = FALSE] %*% b[i]))
  }
  vc   <- as.data.frame(VarCorr(m))
  rand <- setNames(vc$vcov, vc$grp)          # block, site, Residual
  comps <- c(region = fv("^region[^:]*$"),
             type   = fv("^trt[^:]*$"),
             type_x_region = fv(":"),
             rand)
  c(comps / sum(comps), singular = as.numeric(isSingular(m)))
}

vc <- sapply(single.mods, get_varcomp) %>% round(2) %>% t %>% as.data.frame
vc$within <- vc$site + vc$Residual
vc %>% round(2) %>% subset(select=-c(site, Residual, singular))

#get_varcomp("log.sum.volume", cwd.slice)
tab <- sapply(vars, get_varcomp, data=data.slice) %>% t %>% round(2) %>% as.data.frame %>% rename(Transect = Residual, isSingular = V5)
gt(tab, rownames_to_stub = T)

# average plots within site
site_dat <- cbind(forest_by_plot[, c("block","site","trt","region")], forest_vars_transformed) %>%
  group_by(block, site, trt, region) %>%
  summarise(across(everything(), \(x) mean(x, na.rm = TRUE)), .groups = "drop")

site.mods <- lapply(colnames(forest_vars_transformed), function(v)
  lmer(reformulate(c("trt*region", "(1|block)"), response = v), data = site_dat))

sapply(site.mods, get_varcomp) %>% t %>% as.data.frame %>% mutate(var = colnames(forest_vars_transformed))


## multiple var models ----
#### redundancy ----
# pooled correlations include block-block variation
# these are not most important
# Hierarchical clustering of variables by correlation
cor_mat <- cor(forest_vars_transformed, use = "pairwise.complete.obs")
par(mfrow=c(1,1))
heatmap(cor_mat)
plot(hclust(as.dist(1 - abs(cor_mat)), method = "average"),
     main = "Variable Redundancy Dendrogram", ylab = "1 - |r|")
# cool!
# pick one from each
# single-mod sig: log tree_div, logit canopy1, basal_gini, logit p.sugar.area, log densio_var
# log cwd volume could be used instead but has more data quality issues so I'm going with snags
# log densio_mean has linear fit problems
simple_complex_concept$what = c("tree_div",
                                "canopy1",
                                "basal_gini",
                                "p.snags.area",
                                "densio_mean")

select_forest_vars = forest_vars_transformed[ ,
                                              colnames(forest_vars) %in% simple_complex_concept$what]

cor(select_forest_vars, use = "pairwise.complete.obs") 
# basal_gini and log_tree_div have r = 0.53. 
# log_densio_var and log_tree_div have r = 0.53

#### variation ----
pca_res <- prcomp(select_forest_vars, scale. = TRUE)

summary(pca_res) # 70% var in two, 80% var in three axes
round(pca_res$rotation[, 1:3], 2) # Loadings on PC1-PC3
# main axis is basal_gini, densio var, log tree diversity

#plot(scores(pca_res)[,1:2], col=basal_area.plot$trt)
par(mfrow=c(1,1))
biplot(pca_res)
?biplot
points(scores(pca_res), col=ifelse(forest_by_plot$trt == "S", "gray", "black"), pch=19)

plot(pca_res)
plot(scores(pca_res), col=ifelse(basal_area.plot$trt=="C", "black", "gray"), pch=19, cex=1.2)
ordispider(pca_res, groups = basal_area.plot$block)


#### differentiation ----
# now find which variables differentiate trt, AFTER removing block-to-block variation

# Standardize subset response matrix 

Y <- scale(select_forest_vars)

# Partial RDA: variation explained by trt after partialing out block
rda_trt <- rda(Y ~ trt + Condition(block), data = forest_by_plot)
summary(rda_trt)

# Species/variable scores along the single constrained axis (RDA1)
scores(rda_trt, display = "species", choices = c(1:3))
# log_tree_div, log_var_densio,

# Block-restricted permutation test (accounts for nested site structure)
ctrl <- how(blocks = basal_area.plot$block, plots = Plots(strata = basal_area.plot$site, type = "free"), nperm = 9999)
anova(rda_trt, permutations = ctrl)

plot(rda_trt)
points(scores(rda_trt)$sites, col=ifelse(basal_area.plot$trt=="C", "black", "gray"), pch=19, cex=1.2)
scores(rda_trt)$sites %>% as.data.frame %>% mutate(site = basal_area.plot$site) %>% split(.$site) %>% lapply(function(b) segments(b[1,1], b[1,2], b[2,1], b[2,2], lty=3, lwd=.8))

# • Primary conclusion: After accounting for block effects, structural stand characteristics do  significantly differ between complex (C) and simple (S) treatments (\(F_{1,26} = 11.39, p = 0.0036\), explaining 50% of conditional variance).
# • Secondary pattern: Most structural variation (PC1) occurs within blocks regardless of treatment, driven by co-varying canopy density, tree diversity, and basal area inequality (basal_gini) opposed to coarse woody debris decay.

## pair difference matrix ----

dat <- cbind(forest_by_plot[, c("block","site","trt")], forest_vars_transformed)
vars <- colnames(forest_vars_transformed)
sm <- dat %>% group_by(block, site, trt) %>%
  summarise(across(all_of(vars), \(x) mean(x, na.rm=TRUE)), .groups="drop")
S <- sm[sm$trt=="S",]; S <- S[order(S$block),]
C <- sm[sm$trt=="C",]; C <- C[order(C$block),]
D <- as.matrix(C[vars]) - as.matrix(S[vars])      # pairs x variables
# matrix of S-C differences per block
rownames(D) <- S$block
Dz <- sweep(D, 2, apply(as.matrix(sm[vars]), 2, sd, na.rm=TRUE), "/")

data.frame(var = vars,
           d_total = colMeans(Dz, na.rm=TRUE),                          # vs. landscape SD
           d_z     = colMeans(D, na.rm=TRUE) / apply(D, 2, sd, na.rm=TRUE),  # within-pair signal/noise
           prop_pos = colMeans(D > 0, na.rm=TRUE))
heatmap(Dz, margins=c(7,7))                                               # pair x variable

?heatmap


# plotting ----
simple_complex_concept$result <- c("higher in complex",
                                   "higher in complex (marginal)",
                                   "higher in complex",
                                   "inconclusive/variable",
                                   "higher in complex")
simple_complex_concept$region <- c("",
                                   "",
                                   "",
                                   "",
                                   "interaction (low contrast in finger lakes)")

simple_complex_concept$what
names(single.mods)
single.mods$'logit_p.snags.area' %>% summary


### plot
head(forest_vars)
head(forest_vars_transformed)
transformation
backtransformation = function(x, transformation) {
  if(transformation == "log") {xbt = exp(x)}
  if(transformation == "logit") {xbt = plogis(x)}
  if(transformation == "") {xbt = x}
  return(xbt)
}

plot.var <- "p.sugar.area"
colnames(forest_by_plot)
colnames(forest_vars_transformed)[colnames(forest_vars) == plot.var]

m1 <- single.mods[[which(colnames(forest_vars) == plot.var)]]
y <- forest_by_plot[[plot.var]]

# BAD CODE
forest_by_plot <- bees_by_plot
plot.var <- "bees"

plot.ord <- tapply(y, forest_by_plot$site, function(y.sub) {
  y.ord = order(y.sub, decreasing = T)
}) %>% do.call(c, .)

x.ax = case_when(
  forest_by_plot$trt == "S" & plot.ord == 1 ~ 1 - .1,
  forest_by_plot$trt == "S" & plot.ord == 2  ~ 1 + .1,
  forest_by_plot$trt == "C" & plot.ord == 1  ~ 2 - .1,
  forest_by_plot$trt == "C" & plot.ord == 2  ~ 2 + .1,
  .default = NA
)

par(mfrow=c(1,1))

plot(y ~ x.ax, xlim = c(0.5, 2.5), type = "n", xaxt = "n", xlab = "",
     ylab = plot.var)
mtext(c("S", "C"), side = 1, at = c(1, 2), line = 1.5, cex = 1.2)

# 1. Connect the two plots within each site
tapply(seq_len(nrow(forest_by_plot)), forest_by_plot$site, function(i) {
  ord <- order(x.ax[i])
  x.ord <- x.ax[i][ord]
  y.ord <- y[i][ord]
  trt.ord <- forest_by_plot$trt[i][ord]
  reg.ord <- forest_by_plot$region[i][ord]
  line.type <- ifelse(reg.ord[1] == "60- Finger Lakes", 3, 1)
  
  if (length(x.ord) >= 2) {
    segments(x0 = x.ord[1], y0 = y.ord[1],
             x1 = x.ord[2], y1 = y.ord[2],
             lty = line.type, col = ifelse(trt.ord[1] == "S", "gray40", "black"))
  }
  
  points(x.ord, y.ord, pch = 19,
         col = ifelse(trt.ord == "S", "gray", "black"))
})

# 2. Connect treatment plot-means ("S" at x = 1 to "C" at x = 2) within each block
tapply(seq_len(nrow(forest_by_plot)), forest_by_plot$block, function(i) {
  trt.b <- forest_by_plot$trt[i]
  reg.b <- forest_by_plot$region[i]
  y.b <- y[i]
  
  mean.s <- mean(y.b[trt.b == "S"], na.rm = TRUE)
  mean.c <- mean(y.b[trt.b == "C"], na.rm = TRUE)
  
  if (!is.nan(mean.s) && !is.nan(mean.c)) {
    segments(x0 = 1, y0 = mean.s,
             x1 = 2, y1 = mean.c,
             lty = ifelse(reg.b[1] == "60- Finger Lakes", 3, 1),
             lwd = 1.5, col = "black")
  }
})

summary(m1)
emmeans(m1, ~ trt)
plogis(1.15); plogis(0.475)
exp(0.65); exp(0.779)
### end






# post kass planting ----
forest_by_plot <- forest_by_plot %>% left_join(plot_names, by = c("site", "plot"))

forest_by_plot$any.planted <- ifelse(is.na(forest_by_plot$planted), 0 ,  1)

# bloom ----
# add bloom of sugar maple vs. day of year
understory_flowers <- data$understory_flowers %>% 
  mutate(jday = as.POSIXlt(date)$yday,
         floral_units_per_branch = as.numeric(floral_units_per_branch)
         #,
         #total_flowers = case_when(
           
         ))
names(data)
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

with(understory_flowers, plot(jday, flowers))
can.mod <- glmmTMB(flowers ~ poly(jday,2), data = understory_flowers, family=poisson)
emmeans(can.mod, ~jday, at = list(jday = 100:150), type="response") %>%
  as.data.frame %$% points(jday, response, type="l")

exp(0.23)


can.mod <- glmmTMB(flower.p ~ poly(jday,2), data = canopy_flowers, family=Gamma)
emmeans(can.mod, ~jday, at = list(jday = 100:150), type="response") %>%
  as.data.frame %$% points(jday, response, type="l")


points(canopy_flowers$jday, predict(can.mod, type="response"))

canopy_flowers$jday %>% unique %>%length
predict(can.mod, type="response") %>% length

can.mod$frame$`poly(jday, 2)`


head(data$canopy_flowering)
table((data$canopy_flowering$bloom_extent))

# below is chaos ----







