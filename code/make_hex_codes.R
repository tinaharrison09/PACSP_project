# WARNING this takes forever to run and needs interactive input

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

write.csv(hex_codes, "hex_codes.csv")
