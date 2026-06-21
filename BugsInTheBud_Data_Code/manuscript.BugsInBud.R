###ericka kay
####5/23/2025
### code for dissertation chapter 1
### using chirstian's ID"s 
### HAVE COLLAPSED SPECIES BASED ON JEFF KNIGHT AND CHRISTINAS ID'S
library(dplyr)

dat<- read.csv("/Users/erickarkay/Desktop/dissertation /data spreadsheets/field.work/clean.field.bugs1.0.csv")
sort(unique(dat$Morph_spec))

# typo in family of Hemi.18b Set family to "Aphididae" for all Hemi.18b rows
dat$family[dat$Morph_spec == "Hemi.18b"] <- "Aphididae"
#####
# Unique Morph_spec values where family is Aphididae
aphididae_morphs <- sort(unique(dat$Morph_spec[dat$family == "Aphididae"]))
aphididae_morphs
#16 aphid morphospecies - 
#Jeff knight id'ed 8 morphospecies (18b, 22, 30, 31, 37, 38, 39, 46) as Phorodon genus
#of those not id'd to greater resolution by jeff knight there are 4 Hemi morphospecies
# that have abudnacnes less than 10: 24, 47, 50, 52
#of these <10 groups 22, 24, 

# Define the morphospecies to collapse into phorodon genus
collapse_genus <- c( "Hemi.18b", "Hemi.21", "Hemi.22", "Hemi.30", "Hemi.31",
                     "Hemi.37", "Hemi.38", "Hemi.39","Hemi.46")
# Collapse and update taxonomy
dat <- dat %>%
  mutate(
    Morph_spec = ifelse(Morph_spec %in% collapse_genus, "Hemi.30", Morph_spec),
    order = ifelse(Morph_spec == "Hemi.30", "Hemiptera", order),
    family = ifelse(Morph_spec == "Hemi.30", "Aphididae", family),
    subfamily = ifelse(Morph_spec == "Hemi.30", "Aphidinae", subfamily),
    tribe = ifelse(Morph_spec == "Hemi.30", "Macrosiphini", tribe),
    genus = ifelse(Morph_spec == "Hemi.30", "Phorodon", genus))

# Rename Morph_spec from Hemi.30 to Aphid.Phorodon
dat$Morph_spec[dat$Morph_spec == "Hemi.30"] <- "Aphid.Phorodon"

#collapse morphospecies w/ <10 individs into one 
collapse_lowAbund <- c( "Hemi.24", "Hemi.47", "Hemi.50", "Hemi.52")

# Collapse and update taxonomy
dat <- dat %>%
  mutate(
    Morph_spec = ifelse(Morph_spec %in% collapse_lowAbund , "Aphid.unresolv", Morph_spec),
    order = ifelse(Morph_spec == "Hemi.30", "Hemiptera", order),
    family = ifelse(Morph_spec == "Hemi.30", "Aphididae", family),
   )

#jeff id-ed Hemi.79 as Rhopalosiphum rufiabdominale
#collapse morphospecies w/ <10 individs into one 
rufiabdominale<- c( "Hemi.79")
dat <- dat %>%
  mutate(
    Morph_spec = ifelse(Morph_spec %in% rufiabdominale, "Hemi.79", Morph_spec),
    order = ifelse(Morph_spec == "Hemi.79", "Hemiptera", order),
    family = ifelse(Morph_spec == "Hemi.79", "Aphididae", family),
    subfamily = ifelse(Morph_spec == "Hemi.79", "Aphidinae", subfamily),
    tribe = ifelse(Morph_spec == "Hemi.79", "Aphidini", tribe),
    genus = ifelse(Morph_spec == "Hemi.79", "Rhopalosiphum", genus),
    species = ifelse(Morph_spec == "Hemi.79", "rufiabdominale", species)
  )
dat$Morph_spec[dat$Morph_spec == "Hemi.79"] <- "rice.root.aphid"
sort(unique(dat$Morph_spec))

#ericka used lucid aphid key and 83% match was myzus persicae (peach aphid) one Siphuncular in good shape, cmpd eyes
dat <- dat %>%
  mutate(
    Suborder = ifelse(Morph_spec == "Hemi.18", "Sternorrhyncha", suborder),
    family   = ifelse(Morph_spec == "Hemi.18", "Aphididae", family),
    genus    = ifelse(Morph_spec == "Hemi.18", "Myzus", genus),
    species  = ifelse(Morph_spec == "Hemi.18", "persicae", species)
  )

#jeff doesnt think hemi.32 is an aphid and ericka agrees
dat <- dat %>%
  mutate(
    Suborder = ifelse(Morph_spec == "Hemi.32", "Sternorrhyncha", Suborder),
    super_family   = ifelse(Morph_spec == "Hemi.32", "", super_family),
    family   = ifelse(Morph_spec == "Hemi.32", "", family),
    genus    = ifelse(Morph_spec == "Hemi.32", "", genus),
    species  = ifelse(Morph_spec == "Hemi.32", "", species)
  )

# Thrips morphospecies to collapse
thrips <- c("Thys.1", "Thys.2", "Thys.3", "Thys.4", "Thys.5")

# Morphospecies to remove
remove_morphs <- c(
  "Un.ID", "UnID",  "Ara", "Ara.1", "Ara.2", "Ara.4", "Ara.5", "Ara.6",
  "Ara.7", "Ara.8", "Ara.9", "Ara.10", "Ara.11", "Ara.12", "Ara.13", "Ara.14", 
  "Ara.15", "Ara.16", "Ara.18", "Ara.19", "Ara.20", "Ara.21", "Ara.22", "Ara.23",
  "Ara.24", "Ara.25", "Ara.26", "Ara.27", "Ara.28", "Ara.29", "Ara.30", "Ara.31",
  "Ara.32", "Ara.33", "Ara.34", "Ara.35", "Ara.36", "Arac.1"
)

# Collapse thrips and update taxonomy; remove unwanted morphs
dat <- dat %>%
  mutate(
    Morph_spec = ifelse(Morph_spec %in% thrips, "Thys.1", Morph_spec),
    order = ifelse(Morph_spec == "Thys.1", "Thysanoptera", order),
    family = ifelse(Morph_spec == "Thys.1", "Thripidae", family),
    subfamily = ifelse(Morph_spec == "Thys.1", "Panchaetothripinae", subfamily),
    tribe = ifelse(Morph_spec == "Thys.1", NA, tribe),
    genus = ifelse(Morph_spec == "Thys.1", "Caliothrips", genus),
    species = ifelse(Morph_spec == "Thys.1", NA, species)
  ) %>%
  filter(!Morph_spec %in% remove_morphs)

# Find morphospecies with missing or empty feed.guild
missing_guilds <- dat %>%
  filter(is.na(feed.guild) | feed.guild == "") %>%
  distinct(Morph_spec) %>%
  arrange(Morph_spec)

missing_guilds

# Fix the family assignment for Hemi.23
dat <- dat %>%
  mutate(family = ifelse(Morph_spec == "Hemi.23" & family == "Pentatomoidea", 
                         "Pentatomidae", family))

dat <- dat %>%
  mutate(feed.guild = case_when(
    Morph_spec %in% c("Coleo.0", "Coleo.34", "Coleo.42", "Coleo.43") ~ "chewing",
    Morph_spec %in% c("Thys.1", "Hemi.10", "Hemi.14", "Hemi.15", "Hemi.28", 
                      "Hemi.34", "Hemi.89", "Hemi.40", "Hemi.42", "Hemi.43") ~ "sucking",
    Morph_spec %in% c("Mant.2", "Mantophas.1") ~ "predator",
    TRUE ~ feed.guild  # retain existing guild for all others
  ))

#Replace Incorrect spelling of Family Names
dat <- dat %>%
  mutate(family = case_when(
    family %in% c("Coccinelidae", "Coccinellidae") ~ "Coccinellidae",
    family == "Chrysomeloidae" ~ "Chrysomelidae",  # example
    TRUE ~ family
  ))
#correct mispelled fmailies 
dat <- dat %>%
  mutate(
    genus = case_when(
      family == "Nysius" ~ "Nysius",
      family == "Blissus" ~ "Blissus",
      TRUE ~ genus
    ),
    family = case_when(
      family == "Erotylidae?" ~ "Erotylidae",
      family == "Pentatomindae" ~ "Pentatomidae",
      family == "Aphidoidea" ~ "Aphididae",
      family == "Blissus" ~ "Blissidae",      # or another correct family if known
      family == "Nysius" ~ "Lygaeidae",       # or another correct family if known
      TRUE ~ family
    )
  )
#save current cleaned up bug data to computer
#write.csv(dat, "/Users/erickarkay/Desktop/dissertation /data spreadsheets/unr.drought.hemp/unr.bugs/dat.csv")

###############################################
#RENAME LOC_ID SO ITS CORRECT
# Rename loc_ID
dat <- dat %>%
  mutate(loc_ID = case_when(
    loc_ID == "B" ~ "CA Newtown MJ",
    loc_ID == "J" ~ "CA Dutch Flat MJ",
    loc_ID == "M" ~ "CA N. Bloomfield MJ",
    loc_ID == "P" ~ "CA Cedar Crest MJ",
    loc_ID == "MG" ~ "CA Georgetown MJ",
    loc_ID == "Pan" ~ "CA La Barr MJ",
    loc_ID == "Robertis" ~ "CA Vinton Hemp",
    loc_ID == "Hotchkiss.Yoav" ~ "CO Hotchkiss Hemp",
    loc_ID == "CO Culitivators Eaton" ~ "CO Eaton Hemp",
    loc_ID == "CSU CDA Pueblo" ~ "CO Pueblo Hemp",
    loc_ID == "Ball Farm " ~ "CO Ball Farm Hemp",
    loc_ID == "A" ~ "OR Applegate MJ",
    loc_ID == "Dave" ~ "OR Merlin MJ",
    loc_ID == "Daniels farm (columbus)" ~ "NE Cult. Columbus Hemp",
    loc_ID == "starr farm (Hastings)" ~ "NE Cult. Hastings Hemp",
    loc_ID == "columbus feral " ~ "NE Feral Columbus Hemp",
    loc_ID == "De Witt farm" ~ "NE Cult. DeWitt Hemp",
    loc_ID == "De Witt feral" ~ "NE Feral DeWitt Hemp",
    loc_ID == "Gibbon Feral" ~ "NE Feral Gibbon Hemp",
    loc_ID == "Stephens  farm (Gibbon)" ~ "NE Cult. Gibbon Hemp",
    loc_ID == "York feral" ~ "NE Feral York Hemp",
    loc_ID == "Hastings feral" ~ "NE Feral Hastings Hemp",
    loc_ID == "York farm (Terry)" ~ "NE Cult. York Hemp",
    loc_ID == "vetter farm (Aurora):" ~ "NE Cult. Aurora Hemp",
    loc_ID == "Aurora feral"~ "NE Feral Aurora Hemp",
    loc_ID == "UNR"~ "NV UNR Cult Hemp",
    loc_ID == "Lacca"~ "NV Lacca Cult Hemp",
    loc_ID == "Austin"~ "CO Austin Cult Hemp",
    loc_ID == "Ardec"~ "CO Ardec Cult Hemp",
    TRUE ~ loc_ID  # leave other values unchanged
  ))

#"UNR", "Lacca", "Vinton",  "Dutch Flat", "N. Bloomfield", "Newtown", "Georgetown", "Cedar Crest", "La Barr", "Austin", "Ball Farm",
# Step 2: Create a complete list of all sites
all_sites <- dat %>%
  filter(!is.na(loc_ID), loc_ID != "", !is.na(family), family != "") %>%
  distinct(loc_ID, state, chemotype, family)

# Step 3: Exclude "no.bugs" and other unwanted morphospecies for richness calculations
remove_morphs <- c(
  "Un.ID", "UnID", "no.bugs", "Ara", "Ara.1", "Ara.2", "Ara.4", "Ara.5", "Ara.6",
  "Ara.7", "Ara.8", "Ara.9", "Ara.10", "Ara.11", "Ara.12", "Ara.13", "Ara.14", 
  "Ara.15", "Ara.16", "Ara.18", "Ara.19", "Ara.20", "Ara.21", "Ara.22", "Ara.23",
  "Ara.24", "Ara.25", "Ara.26", "Ara.27", "Ara.28", "Ara.29", "Ara.30", "Ara.31",
  "Ara.32", "Ara.33", "Ara.34", "Ara.35", "Ara.36", "Arac.1"
)
# Step 4: Identify sites that only have "no.bugs" (for manual inclusion)
no_bugs_sites <- dat %>%
  filter(Morph_spec == "no.bugs") %>%
  distinct(loc_ID, state, elevation.meters, family)

# Step 5: Calculate richness excluding "no.bugs" and other non-bugs
richness_data <- dat %>%
  filter(!is.na(loc_ID), loc_ID != "", !is.na(family), family != "") %>%
  filter(!Morph_spec %in% remove_morphs) %>%
  group_by(loc_ID, family) %>%
  summarise(morph_richness = n_distinct(Morph_spec), .groups = "drop")

# Step 6: Merge all sites including those with no bugs
richness_data_complete <- all_sites %>%
  left_join(richness_data, by = c("loc_ID", "family")) %>%
  mutate(morph_richness = ifelse(is.na(morph_richness), 0, morph_richness))

# Step 7: Manually add back any missing no-bugs-only sites if necessary
missing_sites <- no_bugs_sites %>%
  filter(!loc_ID %in% richness_data_complete$loc_ID)

if(nrow(missing_sites) > 0) {
  missing_sites <- missing_sites %>%
    mutate(morph_richness = 0, family_grouped = "Other")
  
  richness_data_complete <- bind_rows(richness_data_complete, missing_sites)
}

# Step 8: Identify Top 10 families
top_families <- richness_data_complete %>%
  group_by(family) %>%
  summarise(total_richness = sum(morph_richness)) %>%
  arrange(desc(total_richness)) %>%
  slice_head(n = 10) %>%
  pull(family)

# Step 9: Group families: Top 10 as-is, others as "Other"
richness_data_complete <- richness_data_complete %>%
  mutate(family_grouped = ifelse(family %in% top_families, family, "Other"))

# Step 10: Prepare for plotting: order by state and chemotype
state_order <- c("NV", "CA", "CO", "NE", "OR")

plot_data <- richness_data_complete %>%
  mutate(state = factor(state, levels = state_order)) %>%
  arrange(state, chemotype) %>%
  mutate(loc_ID = factor(loc_ID, levels = unique(loc_ID)))

# Step 11: Plot
library(ggplot2)
ggplot(plot_data, aes(x = loc_ID, y = morph_richness, fill = family_grouped)) +
  geom_bar(stat = "identity", color = "black", size = 0.2) +
  labs(
    x = "Site",
    y = "Morphospecies Richness",
    title = "Morphospecies Richness by Site and Family (Top 10 Highlighted)",
    fill = "Family"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )


# Define your custom hemp10 palette
hemp10 <- c(
  "#844011", "#4E2337", "#607637", "#795435", "#AB3D66",
  "#97BB6A", "darkgoldenrod3", "#3C4A2A",  "#475D5E", "#E7298A","#F0EA7D"
)
theme_minimal(base_family = "Times New Roman")

# Plot using the custom hemp10 colors
ggplot(plot_data, aes(x = loc_ID, y = morph_richness, fill = family_grouped)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Site",
    y = "Morphospecies Richness",
    title = "Morphospecies Richness by Site and Family (Top 10 Highlighted)",
    fill = "Family"
  ) +
  theme_minimal() +
  scale_fill_manual(values = hemp10) +  # <-- use your hemp10 palette here
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )
###############STATEXCHEMOTYPE
library(ggplot2)
library(dplyr)

# Define hemp10 palette
hemp10 <- c(
  "#844011", "#4E2337", "#607637", "#795435", "#AB3D66",
  "#97BB6A", "darkgoldenrod3", "#3C4A2A",  "#475D5E", "#E7298A","#F0EA7D"
)

# Step 1: Create a unique chemotype + state ID
dat <- dat %>%
  mutate(chemotype_state = paste(chemotype, state, sep = "_"))

# Step 2: Prepare full list of chemotype_state and family combinations
all_chemotype_state <- dat %>%
  filter(!is.na(chemotype), chemotype != "", !is.na(family), family != "") %>%
  distinct(chemotype_state, state, chemotype, family)

# Step 3: Calculate richness by chemotype_state and family
remove_morphs <- c(
  "Un.ID", "UnID", "no.bugs", "Ara", "Ara.1", "Ara.2", "Ara.4", "Ara.5", "Ara.6",
  "Ara.7", "Ara.8", "Ara.9", "Ara.10", "Ara.11", "Ara.12", "Ara.13", "Ara.14", 
  "Ara.15", "Ara.16", "Ara.18", "Ara.19", "Ara.20", "Ara.21", "Ara.22", "Ara.23",
  "Ara.24", "Ara.25", "Ara.26", "Ara.27", "Ara.28", "Ara.29", "Ara.30", "Ara.31",
  "Ara.32", "Ara.33", "Ara.34", "Ara.35", "Ara.36", "Arac.1"
)

richness_data <- dat %>%
  filter(!is.na(chemotype_state), chemotype_state != "", !is.na(family), family != "") %>%
  filter(!Morph_spec %in% remove_morphs) %>%
  group_by(chemotype_state, family) %>%
  summarise(morph_richness = n_distinct(Morph_spec), .groups = "drop")

# Step 4: Merge all combinations to include zeros
richness_data_complete <- all_chemotype_state %>%
  left_join(richness_data, by = c("chemotype_state", "family")) %>%
  mutate(morph_richness = ifelse(is.na(morph_richness), 0, morph_richness))

# Step 5: Identify top 10 families
top_families <- richness_data_complete %>%
  group_by(family) %>%
  summarise(total_richness = sum(morph_richness)) %>%
  arrange(desc(total_richness)) %>%
  slice_head(n = 10) %>%
  pull(family)

# Step 6: Group other families
richness_data_complete <- richness_data_complete %>%
  mutate(family_grouped = ifelse(family %in% top_families, family, "Other"))

# Step 7: Arrange chemotype_state nicely

state_order <- c("NV", "CA", "CO", "NE", "OR")

plot_data <- richness_data_complete %>%
  mutate(state = factor(state, levels = state_order)) %>%
  arrange(state, chemotype) %>%
  mutate(chemotype_state = factor(chemotype_state, levels = unique(chemotype_state)))

# Step 8: Plot
ggplot(plot_data, aes(x = chemotype_state, y = morph_richness, fill = family_grouped)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Chemotype-State",
    y = "Morphospecies Richness",
    title = "Morphospecies Richness by Chemotype and State (Top 10 Families Highlighted)",
    fill = "Family"
  ) +
  theme_minimal() +
  scale_fill_manual(values = hemp10) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

############
#chemotype
# Step 1: Filter and clean
dat_filtered <- dat %>%
  filter(!is.na(chemotype), chemotype != "",
         !is.na(family), family != "",
         !is.na(Morph_spec), Morph_spec != "") %>%
  filter(!Morph_spec %in% remove_morphs)

# Step 2: Calculate morphospecies richness by chemotype and family
richness_data <- dat_filtered %>%
  group_by(chemotype, family) %>%
  summarise(morph_richness = n_distinct(Morph_spec), .groups = "drop")

# Step 3: Identify top 10 families overall
top_families <- richness_data %>%
  group_by(family) %>%
  summarise(total = sum(morph_richness), .groups = "drop") %>%
  arrange(desc(total)) %>%
  slice_head(n = 10) %>%
  pull(family)

# Step 4: Group other families
plot_data <- richness_data %>%
  mutate(family_grouped = ifelse(family %in% top_families, family, "Other")) %>%
  group_by(chemotype, family_grouped) %>%
  summarise(morph_richness = sum(morph_richness), .groups = "drop")

# Step 5: Plot
ggplot(plot_data, aes(x = chemotype, y = morph_richness, fill = family_grouped)) +
  geom_bar(stat = "identity") +
  labs(
    x = "Chemotype",
    y = "Morphospecies Richness",
    title = "Morphospecies Richness by Chemotype (Top 10 Families Highlighted)",
    fill = "Family"
  ) +
  theme_minimal ()+
  scale_fill_manual(values = hemp10) +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

cult_hemp_morphs <- unique(dat$Morph_spec[dat$chemotype == "cult.hemp" & !is.na(dat$Morph_spec)])
length(cult_hemp_morphs)

##############################
####----HOW MANY MORPHOSPEICES WERE ID-ED TO SPECIES, GENUS AND FMAILY? ----####
library(dplyr)

# Summarize taxonomic identification level for each Morph_spec
id_levels <- dat %>%
  distinct(Morph_spec, species, genus, family) %>%   # ensure unique entries
  mutate(
    id_level = case_when(
      !is.na(species) & species != "" ~ "species",
      !is.na(genus) & genus != "" ~ "genus",
      !is.na(family) & family != "" ~ "family",
      TRUE ~ "unresolved"
    )
  ) %>%
  count(id_level)

id_levels

##first code double counts some morphospecies so below code should fix that

id_levels <- dat %>%
  # Keep one row per unique Morph_spec and its associated taxonomic info
  distinct(Morph_spec, species, genus, family) %>%
  # For each Morph_spec, determine the highest resolved taxonomic level
  group_by(Morph_spec) %>%
  summarise(
    species_present = any(!is.na(species) & species != ""),
    genus_present   = any(!is.na(genus) & genus != ""),
    family_present  = any(!is.na(family) & family != "")
  ) %>%
  mutate(
    id_level = case_when(
      species_present ~ "species",
      !species_present & genus_present ~ "genus",
      !species_present & !genus_present & family_present ~ "family",
      TRUE ~ "unresolved"
    )
  ) %>%
  count(id_level)

id_levels

#####################
colnames(dat)

pick <- c("Date","state","city_county","elevation.meters","chemotype",
          "product","Morph_spec","order","family","feed.guild")

dat2 <- dat[,which(colnames(dat)%in%pick)]
head(dat2)

table(dat2$Date,dat2$chemotype)	
unique(dat2$product)	
table(dat2$product)

table(dat2$chemotype)

table(dat2$chemotype,dat2$state)


###################################
###################################


#######
## upset plot states by plants
#######

library(UpSetR)
library(dplyr)
library(tidyr)

datTemp <- dat2
datTemp$label <- paste(datTemp$state,datTemp$chemotype, sep="_")
head(datTemp)
dat3 <- datTemp[,c(11,7)]
unique(dat3[,1])

binary_matrix <- dat3 %>%
  mutate(present = 1) %>% 
  pivot_wider(names_from = colnames(dat3)[1], values_from = present, 
              values_fill = list(present = 0),  # Ensures proper fill type
              values_fn = list(present = max))  # Ensures each cell has a single value

binary_matrix <- as.data.frame(binary_matrix)
binary_matrix[,-1] <- lapply(binary_matrix[,-1], as.numeric)
rownames(binary_matrix) <- binary_matrix$Morph_spec
binary_matrix$Morph_spec <- NULL

# order by type
custom_order <- c("NE_feral.hemp","NE_cult.hemp","CO_cult.hemp","NV_cult.hemp","CA_cult.hemp","CA_cult.mj","OR_cult.mj")
binary_matrix <- binary_matrix[, custom_order]

upset(binary_matrix, sets = colnames(binary_matrix), keep.order=T, 
      sets.bar.color = "steelblue", shade.color = "gray80",matrix.color = "steelblue",
      order.by = "freq", main.bar.color = "steelblue", point.size=3)



############
##### find species with the most overlap
temp <- binary_matrix
sort(rowSums(temp),decreasing=T)[1:10]

# Your top morphospecies of interest
top.morphs <- c("Hemi.16", "Aphid.Phorodon", "Thys.1", "Hemi.27", 
                "Neur.1", "Hemi.17", "Hemi.40", "Hemi.63", "Dip.8", "Coleo.1")

# View the result

top.taxonomy <- dat %>%
  filter(Morph_spec %in% top.morphs) %>%
  select(Morph_spec, order, family, subfamily, genus, species) %>%
  distinct()

top.taxonomy

# Subset morphospecies present in exactly 4 of 7 site-chemotype combinations
morphs_4sites <- names(which(rowSums(temp) == 4))

# Inspect their presence/absence across site types
temp[morphs_4sites, ]

#see the 2 taxa in 6 of 7 seites and the 2 in 5 of 6
# Create unique label for each site type (state + chemotype)
dat2$label <- paste(dat2$state, dat2$chemotype, sep = "_")

library(tibble)
# Build a presence-absence matrix of morphospecies by label
binary_matrix <- dat2 %>%
  select(Morph_spec, label) %>%
  mutate(present = 1) %>%
  pivot_wider(names_from = label, values_from = present, values_fill = 0, values_fn = max) %>%
  column_to_rownames("Morph_spec")

# Count in how many unique site types each morphospecies was present
site_counts <- rowSums(binary_matrix)

# Find morphospecies in 6 or 5 site types
morphs_6sites <- names(site_counts[site_counts == 6])
morphs_5sites <- names(site_counts[site_counts == 5])
morphs_4sites <- names(site_counts[site_counts == 4])

# View the names
print("Morphospecies in 6 of 7 sites:")
print(morphs_6sites)

print("Morphospecies in 5 of 7 sites:")
print(morphs_5sites)

print("Morphospecies in 4 of 7 sites:")
print(morphs_4sites)

# Retrieve taxonomic info
dat_tax <- dat2 %>%
  filter(Morph_spec %in% c(morphs_6sites, morphs_5sites, morphs_4sites)) %>%
  select(Morph_spec, order, family) %>%
  distinct()

print(dat_tax)

# Create Word document and add table
doc <- read_docx() %>%
  body_add_par("Table: Taxonomic Information for Widespread Morphospecies", style = "heading 2") %>%
  body_add_table(value = dat_tax, style = "table_template")

# Save the document
print(doc, target = "widespread_morphospecies_taxa.docx")


##############table of subset of widespread AND abundant taxa
# Step 1: Define widespread morphospecies manually
widespread_morphs <- c("Neur.1", "Thys.1", "Hemi.16", "Hemi.17", 
                       "Aphid.Phorodon", "Hemi.27", "Hemi.40", "Hemi.63")

# Step 2: Get top 12 most abundant morphospecies by Morph_spec
top_abund_morphs <- names(sort(table(dat$Morph_spec), decreasing = TRUE)[1:12])

# Step 3: Find intersection
overlap_morphs <- intersect(widespread_morphs, top_abund_morphs)

# Step 4: Pull one row per Morph_spec for taxonomic summary
taxa_overlap <- dat %>%
  filter(Morph_spec %in% overlap_morphs) %>%
  group_by(Morph_spec) %>%
  slice(1) %>%  # Take the first row per Morph_spec
  ungroup() %>%
  select(Morph_spec, order, family, genus, species)

# View result-this shows the overlap of the most widespread (at least 4 sites) taxa
# that are all in the top 12 most abundant taxa
print(taxa_overlap)

# Create Word document and add table
doc <- read_docx() %>%
  body_add_par("Table: Morphospecies that are Both Widespread and Abundant", style = "heading 2") %>%
  body_add_table(value = taxa_overlap, style = "table_template")

# Save the document
print(doc, target = "widespread_abundant_morphospecies.docx")



####################################
####################################
#####################
## curves
library(vegan)

unique(dat2$chemotype)

par(mfrow=c(1,3))

datT <- dat2[dat2$chemotype == "cult.mj",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")  
plot(sac, ci.type="polygon", col="blue", lwd=2, ci.lty=0, ci.col=rgb(0.2, 0.2, 1, 0.2),
     xlab="Number of Samples (Dates)", ylab="Species Richness",
     main="cult mj")


datT <- dat2[dat2$chemotype == "cult.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")  
plot(sac, ci.type="polygon", col="blue", lwd=2, ci.lty=0, ci.col=rgb(0.2, 0.2, 1, 0.2),
     xlab="Number of Samples (Dates)", ylab="Species Richness",
     main="cult hemp")


datT <- dat2[dat2$chemotype == "feral.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")  
plot(sac, ci.type="polygon", col="blue", lwd=2, ci.lty=0, ci.col=rgb(0.2, 0.2, 1, 0.2),
     xlab="Number of Samples (Dates)", ylab="Species Richness",
     main="feral hemp")

##########################
#BELOW EDIT ACCUMULATION CURVES SO THEY ARE SQUARE AND NOT RECTABLES
library(vegan)

# Make individual square plots
# Each plotted separately

# Set plot window to be square
par(mfrow=c(1,1))  # Only one plot at a time
par(pty = "s")     # "s" = square plotting region

# -- CULT MJ
datT <- dat2[dat2$chemotype == "cult.mj",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")

plot(sac, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Cultivated Marijuana",
     xlim = c(0, max(sac$sites)), ylim = c(0, max(sac$richness)))  # Force nice x and y scales

# -- CULT HEMP
par(pty = "s")  # Square again

datT <- dat2[dat2$chemotype == "cult.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")

plot(sac, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Cultivated Hemp",
     xlim = c(0, max(sac$sites)), ylim = c(0, max(sac$richness)))

# -- FERAL HEMP
par(pty = "s")  # Square again

datT <- dat2[dat2$chemotype == "feral.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")

plot(sac, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Feral Hemp",
     xlim = c(0, max(sac$sites)), ylim = c(0, max(sac$richness)))


# FERAL HEMP2 revised axis limits
par(pty = "s")

datT <- dat2[dat2$chemotype == "feral.hemp", ]
df <- datT[, c(1, 7)]
df$Date <- as.factor(df$Date)

species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")

plot(sac, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)",
     ylab = "Species Richness",
     main = "Feral Hemp",
     xlim = c(0, 20),
     ylim = c(0, 60))


# FERAL HEMP 3
par(pty = "s")
datT <- dat2[dat2$chemotype == "feral.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac <- specaccum(species_matrix, method = "random")

plot(sac, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Feral Hemp",
     xlim = c(1, max(sac$sites)), ylim = c(0, max(sac$richness)))


####################################
# give all three curves same y-axis
# Before plotting, get the global max species richness

# -- CULT MJ
datT <- dat2[dat2$chemotype == "cult.mj",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac_cultmj <- specaccum(species_matrix, method = "random")

# -- CULT HEMP
datT <- dat2[dat2$chemotype == "cult.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac_culthemp <- specaccum(species_matrix, method = "random")

# -- FERAL HEMP
datT <- dat2[dat2$chemotype == "feral.hemp",]
df <- datT[,c(1,7)]
df$Date <- as.factor(df$Date)
species_matrix <- table(df$Date, df$Morph_spec)
sac_feral <- specaccum(species_matrix, method = "random")

# Find global maximum richness
global_max <- max(c(sac_cultmj$richness, sac_culthemp$richness, sac_feral$richness))

# Now plot each one individually but use the same ylim!
par(pty = "s")

# Plot 1
plot(sac_cultmj, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Cultivated Marijuana",
     xlim = c(0, max(sac_cultmj$sites)), ylim = c(0, global_max))

# Plot 2
par(pty = "s")
plot(sac_culthemp, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Cultivated Hemp",
     xlim = c(0, max(sac_culthemp$sites)), ylim = c(0, global_max))

# Plot 3
par(pty = "s")
plot(sac_feral, ci.type = "polygon", col = "blue", lwd = 2, ci.lty = 0,
     ci.col = rgb(0.2, 0.2, 1, 0.2),
     xlab = "Number of Samples (Dates)", ylab = "Species Richness",
     main = "Feral Hemp",
     xlim = c(0, max(sac_feral$sites)), ylim = c(0, global_max))


###########
#matt suggested we also create curves for each chemotype and state

# Get all unique combinations of state and chemotype
combinations <- unique(dat2[, c("state", "chemotype")])

# Step 1: Precompute the global maximum species richness
max_richness <- 0

for (i in 1:nrow(combinations)) {
  this_state <- combinations$state[i]
  this_chem <- combinations$chemotype[i]
  
  datT <- dat2[dat2$state == this_state & dat2$chemotype == this_chem, ]
  if (nrow(datT) < 2) next
  
  df <- datT[, c("Date", "Morph_spec")]
  df$Date <- as.factor(df$Date)
  species_matrix <- table(df$Date, df$Morph_spec)
  if (nrow(species_matrix) < 2) next
  
  sac <- specaccum(species_matrix, method = "random")
  max_richness <- max(max_richness, max(sac$richness))
}

# Step 2: Plot with shared y-axis
for (i in 1:nrow(combinations)) {
  
  this_state <- combinations$state[i]
  this_chem <- combinations$chemotype[i]
  
  datT <- dat2[dat2$state == this_state & dat2$chemotype == this_chem, ]
  if (nrow(datT) < 2) next
  
  df <- datT[, c("Date", "Morph_spec")]
  df$Date <- as.factor(df$Date)
  species_matrix <- table(df$Date, df$Morph_spec)
  if (nrow(species_matrix) < 2) next
  
  sac <- specaccum(species_matrix, method = "random")
  
  # Set square plot
  par(mfrow = c(1,1), pty = "s")
  
  plot(sac, 
       ci.type = "polygon", 
       col = "blue", lwd = 2, ci.lty = 0,
       ci.col = rgb(0.2, 0.2, 1, 0.2),
       xlab = "Number of Samples (Dates)", 
       ylab = "Species Richness",
       main = paste(this_state, this_chem, sep = " - "),
       xlim = c(0, max(sac$sites)), 
       ylim = c(0, max_richness))
}


####################################
#######
## rank abundance
#######
#######################
#######################
library(ggplot2)
library(ggrepel)

head(dat2)
dat4 <- dat2[,c(2,7)]
head(dat4)

species_data <- dat4$Morph_spec
species_abundance <- table(species_data)

# Exclude species below some threshold
species_abundance_filtered <- species_abundance[species_abundance > 3]
species_abundance_sorted <- sort(species_abundance_filtered, decreasing = TRUE)
head(species_abundance_sorted)

# Create a data frame for the rank-abundance plot
df <- data.frame(
  rank = 1:length(species_abundance_sorted),
  abundance = species_abundance_sorted,
  species = names(species_abundance_sorted)
)

# Rename the column to 'abundance'
colnames(df)[colnames(df) == "abundance.Freq"] <- "abundance"

ggplot(df, aes(x = rank, y = abundance)) +
  geom_point(color = "blue") +  
  geom_line(color = "blue") +   
  scale_y_log10() + 
  geom_text_repel(aes(label = species), 
                  box.padding = 0.25, 
                  point.padding = 0.75,
                  max.overlaps = 20,  
                  size = 3, 
                  angle = 0,  
                  color = "black") +
  labs(x = "Rank", y = "Abundance", title = "Rank Abundance Plot") +
  theme_minimal() + 
  # Clean theme for the plot
  theme(panel.border = element_rect(color = "black", fill = NA, size = 1),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank())  # Add box around the plot



#########################
#treemap figs
#install.packages("treemapify")
library("treemapify")
# Define your palette
hemp9 <- c(
   "#607637","#AB3D66", "#795435", "#4E2337", 
  "#97BB6A", "darkgoldenrod3", "#475D5E", "#844011","#E7298A"
)

# 1. Find top 6 orders for the treemap
top5_orders <- dat %>%
  filter(!is.na(order), order != "") %>%
  count(order, name = "abundance") %>%
  arrange(desc(abundance)) %>%
  slice_head(n = 6) %>%
  pull(order)

# 2. Find all orders with abundance > 10 for the pie chart
orders_gt10 <- dat %>%
  filter(!is.na(order), order != "") %>%
  count(order, name = "abundance") %>%
  filter(abundance > 10) %>%
  arrange(desc(abundance)) %>%
  pull(order)

# 3. Create a color vector that matches orders in the pie chart
# Assign colors to top5 first, then additional orders get leftover colors
all_orders_for_colors <- unique(c(top5_orders, orders_gt10))
color_vector <- setNames(rep(hemp9, length.out = length(all_orders_for_colors)), all_orders_for_colors)

#################################
# --- TREEMAP (only top 6 orders) ---
treemap_data <- dat %>%
  filter(order %in% top5_orders, !is.na(family), family != "") %>%
  count(order, family) %>%
  mutate(label = paste0(family, " (", n, ")")) %>%
  mutate(order = factor(order, levels = top5_orders))  # lock levels

ggplot(treemap_data, aes(area = n, fill = order, label = label, subgroup = order)) +
  geom_treemap() +
  geom_treemap_text(
    colour = "white", place = "centre", reflow = TRUE, grow = TRUE, size = 10/.pt
  ) +
  facet_wrap(~ order) +
  scale_fill_manual(values = color_vector[top5_orders]) +
  labs(title = "Treemap of Family Abundance (Top 5 Orders)") +
  theme_minimal() +
  theme(panel.grid = element_blank())

# --- PIE CHART (all orders with abundance > 10) ---
order_data <- dat %>%
  filter(order %in% orders_gt10, !is.na(order), order != "") %>%
  count(order, name = "abundance") %>%
  arrange(desc(abundance)) %>%
  mutate(order = factor(order, levels = orders_gt10))  # lock levels

ggplot(order_data, aes(x = "", y = abundance, fill = order)) +
  geom_col(width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(values = color_vector[orders_gt10]) +
  labs(
    title = "Arthropod Abundance by Order (>10 Abundance)",
    fill = "Order",
    x = NULL, y = NULL
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

###############################
# Create richness table grouped by state
library(officer)
# Calculate richness per loc_ID
richness_by_loc <- dat %>%
  group_by(loc_ID) %>%
  summarise(Richness = n_distinct(Morph_spec)) %>%
  left_join(dat %>% select(loc_ID, state) %>% distinct(), by = "loc_ID") %>%
  arrange(state, loc_ID) %>%
  rename(Location = loc_ID, State = state)

# Create Word document and add table
doc <- read_docx() %>%
  body_add_par("Table: Morphospecies Richness by Location and State", style = "heading 2") %>%
  body_add_table(value = richness_by_loc, style = "table_template")

#Save the Word document
#print(doc, target = "richness_by_location.docx")

################################
#table of top 12 most abundant morphospecies
# Step 1: Count total abundance per Morph_spec
abund_by_morph <- dat %>%
  group_by(Morph_spec) %>%
  summarise(Abundance = n(), .groups = "drop")

# Step 2: Get distinct taxonomy for each Morph_spec (one row per Morph_spec)
taxonomy_lookup <- dat %>%
  select(Morph_spec, order, family, genus, species) %>%
  distinct()

# Step 3: Join taxonomy info to abundance and select top 12
top_12 <- abund_by_morph %>%
  arrange(desc(Abundance)) %>%
  slice_head(n = 12) %>%
  left_join(taxonomy_lookup, by = "Morph_spec") %>%
  select(Morph_spec, order, family, genus, species, Abundance)

# Step 4: Export to Word
doc <- read_docx() %>%
  body_add_par("Table: Top 12 Most Abundant Morphospecies with Taxonomy", style = "heading 2") %>%
  body_add_table(value = top_12, style = "table_template")

# Uncomment to save the file
print(doc, target = "top_12_morphospecies.docx")

###########################
#REPORT STYLE TABLE WITH ORDER THEN FAMILY WITH INFO FOR ALL MORPHOS
# Clean up missing taxonomy
dat_clean <- dat %>%
  mutate(
    subfamily = ifelse(is.na(subfamily) | subfamily == "", "NA", subfamily),
    genus = ifelse(is.na(genus) | genus == "", "NA", genus),
    species = ifelse(is.na(species) | species == "", "NA", species)
  )

# State presence (as string)
state_presence <- dat_clean %>%
  group_by(Morph_spec) %>%
  summarise(states = paste(sort(unique(state)), collapse = ","), .groups = "drop")

# Abundance per chemotype
chemotype_abund <- dat_clean %>%
  group_by(Morph_spec, chemotype) %>%
  summarise(abund = n(), .groups = "drop") %>%
  pivot_wider(names_from = chemotype, values_from = abund, values_fill = 0)

# Merge taxonomic info
summary_df <- dat_clean %>%
  distinct(order, family, Morph_spec, subfamily, genus, species) %>%
  left_join(state_presence, by = "Morph_spec") %>%
  left_join(chemotype_abund, by = "Morph_spec")

# Split and print by order/family
orders <- unique(summary_df$order)

for (ord in orders) {
  cat("\n\n### ORDER:", ord, "\n\n")
  fams <- unique(summary_df$family[summary_df$order == ord])
  
  for (fam in fams) {
    cat("#### Family:", fam, "\n")
    
    subset_df <- summary_df %>%
      filter(order == ord, family == fam) %>%
      select(Morph_spec, subfamily, genus, species, states, `cult.hemp`, `cult.mj`, `feral.hemp`)
    
    print(subset_df, row.names = FALSE)
    cat("\n\n")
  }
}

library(dplyr)
library(tidyr)

# Step 1: Fill missing taxonomy with "NA" for clean display
dat_clean <- dat %>%
  mutate(across(c(subfamily, genus, species), ~ ifelse(is.na(.) | . == "", "NA", .)))

# Step 2: Get presence by state
state_presence <- dat_clean %>%
  group_by(Morph_spec) %>%
  summarise(states = paste(sort(unique(state)), collapse = ","), .groups = "drop")

# Step 3: Abundance by chemotype
chemotype_abund <- dat_clean %>%
  group_by(Morph_spec, chemotype) %>%
  summarise(abund = n(), .groups = "drop") %>%
  pivot_wider(names_from = chemotype, values_from = abund, values_fill = 0)

# Step 4: Merge taxonomy, state presence, and abundance
summary_df <- dat_clean %>%
  distinct(order, family, Morph_spec, subfamily, genus, species) %>%
  left_join(state_presence, by = "Morph_spec") %>%
  left_join(chemotype_abund, by = "Morph_spec")

# Step 5: Create a list of data frames by Order and Family
family_tables <- list()

orders <- sort(unique(summary_df$order))

for (ord in orders) {
  fams <- sort(unique(summary_df$family[summary_df$order == ord]))
  
  for (fam in fams) {
    key <- paste0(ord, "_", fam) %>%
      gsub("[^[:alnum:]_]", "_", .)  # Clean names for file export if needed
    
    subset_df <- summary_df %>%
      filter(order == ord, family == fam) %>%
      select(
        Morphospecies = Morph_spec,
        Subfamily = subfamily,
        Genus = genus,
        Species = species,
        States = states,
        `Cultivated Hemp` = `cult.hemp`,
        `Cultivated Marijuana` = `cult.mj`,
        `Feral Hemp` = `feral.hemp`
      )
    
    family_tables[[key]] <- subset_df
  }
}

# View one example table (optional)
family_tables[["Hemiptera_Aphididae"]]

#########################
#BELOW IS BEST FOR TABLES IN WORD!
# Load required packages
#install.packages("officer")

library(officer)
doc <- read_docx()

orders <- unique(gsub("_.*", "", names(family_tables)))

for (ord in sort(orders)) {
  doc <- body_add_par(doc, paste("Order:", ord), style = "heading 1")
  
  fam_names <- names(family_tables)[grepl(paste0("^", ord, "_"), names(family_tables))]
  
  for (fam_key in sort(fam_names)) {
    fam <- sub(paste0(ord, "_"), "", fam_key)
    
    doc <- body_add_par(doc, paste("Family:", fam), style = "heading 2")
    
    tbl <- family_tables[[fam_key]]
    doc <- body_add_table(doc, tbl, style = "Normal")  # use 'Normal' instead of 'Table Grid'
    doc <- body_add_par(doc, "")
  }
}

#print(doc, target = "family_tables_by_order.docx")
#saves to working directoy 
getwd()


############
#additions based on Matt's feedback on manuscript
library(dplyr)

dat %>%
  distinct(Morph_spec, loc_ID) %>%      # Get unique Morph_spec-loc_ID combinations
  count(Morph_spec) %>%                 # Count how many loc_IDs each Morph_spec is found in
  filter(n == 1) %>%                    # Keep those found in only one loc_ID
  tally()                               # Count how many such Morph_spec exist

dat %>%
  distinct(Morph_spec, chemotype) %>%  # Unique Morph_spec–chemotype combinations
  count(Morph_spec) %>%                # Count how many chemotypes each Morph_spec occurs in
  filter(n == 1) %>%                   # Keep those found in only one chemotype
  tally()                              # Count how many such Morph_spec exist

n_distinct(dat$Morph_spec)
sort(unique(dat$Morph_spec))

#same with base r to doubel check
# Count how many locations each Morph_spec occurs in
morph_loc_counts <- table(dat$Morph_spec, dat$loc_ID)

# Find Morph_spec that occur in exactly one location
morph_single_loc <- rowSums(morph_loc_counts > 0) == 1

# Get the total number
sum(morph_single_loc)

####
# Count how many chemotypes each Morph_spec occurs in
morph_chem_counts <- table(dat$Morph_spec, dat$chemotype)

# Find Morph_spec that occur in exactly one chemotype
morph_single_chem <- rowSums(morph_chem_counts > 0) == 1

# Get the total number
sum(morph_single_chem)

###
length(unique(dat$Morph_spec))

############unique morphospecies on each chemotype
# Create a table of Morph_spec and chemotype combinations
tab <- table(dat$Morph_spec, dat$chemotype)

# Determine which morphospecies are found in only one chemotype
unique_to_chemotype <- apply(tab, 1, function(x) sum(x > 0) == 1)

# Subset the table to those morphospecies
only_one_chemotype <- tab[unique_to_chemotype, ]

# Count how many are unique to each chemotype
colSums(only_one_chemotype > 0)

####site with greatest richness
# Get richness (number of unique Morph_spec) per loc_ID
richness_by_loc <- tapply(dat$Morph_spec, dat$loc_ID, function(x) length(unique(x)))

# Find the loc_ID with the highest richness
richest_loc <- names(which.max(richness_by_loc))
max_richness <- max(richness_by_loc)

# Show result
cat("The location with the highest Morph_spec richness is", richest_loc, "with", max_richness, "unique morphospecies.\n")

length(unique(dat$Morph_spec[dat$loc_ID == "CA N. Bloomfield MJ"]))


#########new taxa table
library(dplyr)
library(tidyr)
library(officer)

# Step 1: Clean up missing taxonomy with "NA" strings
dat_clean <- dat %>%
  mutate(across(c(order, family, subfamily, genus, species), ~ ifelse(is.na(.) | . == "", "NA", .)))

# Step 2: Get presence by state
state_presence <- dat_clean %>%
  group_by(Morph_spec) %>%
  summarise(states = paste(sort(unique(state)), collapse = ","), .groups = "drop")

# Step 3: Abundance by chemotype
chemotype_abund <- dat_clean %>%
  group_by(Morph_spec, chemotype) %>%
  summarise(abund = n(), .groups = "drop") %>%
  pivot_wider(names_from = chemotype, values_from = abund, values_fill = 0)

# Step 4: Merge taxonomy, state presence, and abundance
summary_df <- dat_clean %>%
  distinct(order, family, Morph_spec, subfamily, genus, species) %>%
  left_join(state_presence, by = "Morph_spec") %>%
  left_join(chemotype_abund, by = "Morph_spec")

# Step 5: Replace "NA" text for unknown orders/families
summary_df <- summary_df %>%
  mutate(
    order = ifelse(order == "NA", "Unknown_Order", order),
    family = ifelse(family == "NA", "Unknown_Family", family)
  )

# Step 6: Create a list of data frames by Order and Family
family_tables <- list()

orders <- sort(unique(summary_df$order))

for (ord in orders) {
  fams <- sort(unique(summary_df$family[summary_df$order == ord]))
  
  for (fam in fams) {
    key <- paste0(ord, "_", fam) %>%
      gsub("[^[:alnum:]_]", "_", .)  # Clean names for safe file export
    
    subset_df <- summary_df %>%
      filter(order == ord, family == fam) %>%
      select(
        Morphospecies = Morph_spec,
        Subfamily = subfamily,
        Genus = genus,
        Species = species,
        States = states,
        `Cultivated Hemp` = `cult.hemp`,
        `Cultivated Marijuana` = `cult.mj`,
        `Feral Hemp` = `feral.hemp`
      )
    
    family_tables[[key]] <- subset_df
  }
}

# Step 7: Export to Word document
library(officer)

doc <- read_docx()

for (ord in orders) {
  doc <- body_add_par(doc, paste("Order:", ord), style = "heading 1")
  
  fam_names <- names(family_tables)[grepl(paste0("^", ord, "_"), names(family_tables))]
  
  for (fam_key in fam_names) {
    fam <- sub(paste0(ord, "_"), "", fam_key)
    
    doc <- body_add_par(doc, paste("Family:", fam), style = "heading 2")
    
    tbl <- family_tables[[fam_key]]
    
    if (nrow(tbl) > 0) {
      doc <- body_add_table(doc, value = tbl, style = "Normal")
    } else {
      doc <- body_add_par(doc, "(No data)", style = "Normal")
    }
    
    doc <- body_add_par(doc, "")  # Add spacing
  }
}

# Save the document
print(doc, target = "complete_taxa_table.docx")


library(dplyr)
library(tidyr)
library(officer)

# Step 1: Clean up taxonomic fields according to custom rules
dat_clean <- dat %>%
  mutate(
    subfamily = ifelse(is.na(subfamily) | subfamily == "", "-", subfamily),
    genus = ifelse(is.na(genus) | genus == "", "-", genus),
    species = case_when(
      genus != "-" & (is.na(species) | species == "") ~ "spp.",
      genus == "-" & (is.na(species) | species == "") ~ "",  # species stays blank if genus is "-"
      TRUE ~ species
    )
  )

# Step 2: Get presence by state
state_presence <- dat_clean %>%
  group_by(Morph_spec) %>%
  summarise(states = paste(sort(unique(state)), collapse = ","), .groups = "drop")

# Step 3: Abundance by chemotype
chemotype_abund <- dat_clean %>%
  group_by(Morph_spec, chemotype) %>%
  summarise(abund = n(), .groups = "drop") %>%
  pivot_wider(names_from = chemotype, values_from = abund, values_fill = 0)

# Step 4: Merge taxonomy, state presence, and abundance
summary_df <- dat_clean %>%
  distinct(order, family, Morph_spec, subfamily, genus, species) %>%
  left_join(state_presence, by = "Morph_spec") %>%
  left_join(chemotype_abund, by = "Morph_spec") %>%
  mutate(
    order = ifelse(is.na(order) | order == "", "Unknown_Order", order),
    family = ifelse(is.na(family) | family == "", "Unknown_Family", family),
    `Genus and Species` = trimws(paste(genus, species))
  )

# Step 5: Create a list of data frames by Order and Family
family_tables <- list()

orders <- sort(unique(summary_df$order))

for (ord in orders) {
  fams <- sort(unique(summary_df$family[summary_df$order == ord]))
  
  for (fam in fams) {
    key <- paste0(ord, "_", fam) %>%
      gsub("[^[:alnum:]_]", "_", .)  # Clean names
    
    subset_df <- summary_df %>%
      filter(order == ord, family == fam) %>%
      select(
        Morphospecies = Morph_spec,
        Subfamily = subfamily,
        `Genus and Species`,
        States = states,
        `Cultivated Hemp` = `cult.hemp`,
        `Cultivated Marijuana` = `cult.mj`,
        `Feral Hemp` = `feral.hemp`
      )
    
    family_tables[[key]] <- subset_df
  }
}

# Step 6: Export to Word document
doc <- read_docx()

for (ord in orders) {
  doc <- body_add_par(doc, paste("Order:", ord), style = "heading 1")
  
  fam_names <- names(family_tables)[grepl(paste0("^", ord, "_"), names(family_tables))]
  
  for (fam_key in fam_names) {
    fam <- sub(paste0(ord, "_"), "", fam_key)
    
    doc <- body_add_par(doc, paste("Family:", fam), style = "heading 2")
    
    tbl <- family_tables[[fam_key]]
    
    if (nrow(tbl) > 0) {
      doc <- body_add_table(doc, value = tbl, style = "Normal")
    } else {
      doc <- body_add_par(doc, "(No data)", style = "Normal")
    }
    
    doc <- body_add_par(doc, "")  # spacing
  }
}

# Step 7: Save the document
print(doc, target = "complete_taxa_table.docx")




total_richness_by_chemotype <- aggregate(morph_richness ~ chemotype, data = richness_data, sum)

print(total_richness_by_chemotype)


###############
#determine how many insects collected from each location, stateXchemotyps, 
df <- dat[df$Morph_spec != "no.bugs", ]
library(dplyr)

insects_per_loc <- df %>%
  count(loc_ID, name = "total_insects") %>%
  arrange(loc_ID)


insects_per_state_chemotype <- df %>%
  count(state, chemotype, name = "total_insects")

insects_per_chemotype <- df %>%
  count(chemotype, name = "total_insects")

library(tidyr)

# Step 1: Count actual occurrences
insects_per_state_chemotype <- df %>%
  count(state, chemotype, name = "total_insects")

# Step 2: Fill in missing combinations with zero
insects_complete <- insects_per_state_chemotype %>%
  complete(
    state = unique(df$state),
    chemotype = unique(df$chemotype),
    fill = list(total_insects = 0)
  )











