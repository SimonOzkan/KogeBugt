library(dplyr)
library(tidyr)
library(ggplot2)
library(ggsankey)
library(readr)
library("ggsci")

folder_path <- "C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\KogeBugt\\tikta\\result_folder"

df2 <- readRDS("C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA\\R_scripts\\example_impact_per_EC_P.Rds")
#df_pr_ec <- read_csv("Results_tikta/Results_2025/NorthSea/Contribution_per_ecosystem_component.csv")
#df_pr_press <- read_csv("Results_tikta/Results_2025/NorthSea/Contribution_per_pressure.csv")



###### Koge Bugt 2025 climate scenarios ####################
# df2025 <- read_csv(file.path(folder_path, "Combined_contributions.csv"),
#                    locale = locale(encoding = "latin1")) %>%
#   rename(Impact = Effect) 

df2025 <- read_csv(file.path(folder_path,"CEA_SCAIRM_score", "Combined_contributions_SCAIRM.csv"),
                   locale = locale(encoding = "latin1")) %>%
  rename(Impact = Effect) 



df <- df2025

df <- df %>%
  rename("Ecosystem" = "Ecosystem component dataset") %>%
  mutate(Ecosystem = str_remove(Ecosystem, "EC_"),
         Ecosystem = gsub("_"," ",Ecosystem))


# get the P names in descending order of impact

sort_P <- df %>%
  group_by(Pressure) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(Pressure)


# get the EC names in descending order of impact

sort_EC <- df %>%
  group_by(Ecosystem) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(Ecosystem)


# colours for the plot

# colours named according to the P / EC they should match

# tildel farver til preslagene

cols <- setNames(ggsci::pal_igv()(length(sort_P)), sort_P)


# rearrange the data to sankey structure

dfs <- df %>%
  #filter(I>limit_I) %>% # optional - exclude values which are very small
  ggsankey::make_long(Pressure, Ecosystem, value=Impact)

# arrange the node names using the orders calculated previously

node_levels <- c(sort_P,sort_EC)
node_levels <- rev(node_levels)

dfs$node <- factor(dfs$node,levels=node_levels)
dfs$next_node <- factor(dfs$next_node,levels=node_levels)


# create the labels as percentages to be plotted using geom_text

# we have the width for each segment but we need to calculate the
# y-positions for the labels 
# this is the cumulative sum of segment widths from the bottom

dflabs <- dfs %>%
  group_by(x, node) %>%
  summarise(value=sum(value,na.rm=T), .groups="drop") %>%
  group_by(x) %>%
  mutate(pct = paste0(format(100*value/sum(value,na.rm=T),digits=1,nsmall=1,trim=T),"%")) %>%
  arrange(x,value) %>%
  mutate(val_acc=cumsum(value)) %>%
  mutate(rowno=row_number())


# now each node has the cumulative sum including it's own value
# this is the y-position for the top of its segment 

# we offset the values by 1 row, so the value of the preceding segment get the 
# y-value of the preceding segment as it's bottom y-value (val0)

dflabs$val0 <- c(0,dflabs$val_acc[1:(length(dflabs$val_acc)-1)] )


# we have a problem with the switch from GroupP to GroupEC
# where the first GroupEC gets it's bottom value from the last GroupP
# luckily, we have numbered the rows within each group
# so if rownumber is 1, the bottom value (val0) is set to 0

dflabs <- dflabs %>%
  mutate(val0=ifelse(rowno==1,0,val0))


# now we can get the y-value at the middle of each segment by taking the 
# average of its top and bottom values

dflabs <- dflabs %>%
  rowwise() %>%
  mutate(y=(val0+val_acc)/2) %>%
  ungroup() 

# adding information about whether the height of a segment is less than some
# limit - we will use this later to split labels into two groups

frac_limit_small <- 0.1

dflabs <- dflabs %>%
  group_by(x) %>%
  mutate(small=ifelse(frac_limit_small > value/sum(value,na.rm=T),T,F)) %>%
  ungroup()

# because it's a sankey plot, for some reason we still need the 
# next_node and value columns in the dataframes for geom_text
# but we set them to NA

dflabs <- dflabs %>%    
  select(x,node,y,pct,small) %>%
  mutate(next_x=ifelse(x=="GroupP","GroupEC",NA),
         next_node=NA, value=NA) %>%
  mutate(node=paste0(node," (",pct,")"))


# now split the labels into those for pressures (left)...

dflabs_left <- dflabs %>%
  filter(!is.na(next_x))

# ...and those for ECs (right)

dflabs_right <- dflabs %>%
  filter(is.na(next_x)) 


# after a first attempt at plotting the results, the left (P) labels were very crowded
# now we split the left labels into 2 groups: (1) those from small segments
# (fraction of the total below frac_limit_small) (2) the rest
# we will use ggrepel to plot the labels for the small segments at distance from
# from the bars 

dflabs_left2 <- dflabs_left %>%
  filter(small==TRUE)

dflabs_left <- dflabs_left %>%
  filter(small==FALSE)


p<-ggplot(dfs, aes(x = x, 
                   next_x=next_x, 
                   node=node, 
                   next_node=next_node,
                   fill=node,
                   label=node,
                   value=value)) +
  geom_alluvial(space=0,
                flow.alpha = 0.3,
                node.alpha = 0.6,
                node.color = 1, 
                width=0.1) +
  theme_void() + 
  scale_fill_manual(values=cols, na.value="#FFFFFF") + 
  ggrepel::geom_text_repel(data=dflabs_left2, aes(label=node, y=y),
                           size = 3, direction = "y", nudge_x = -0.5, #-2,
                           segment.alpha=0.5, hjust=0, force_pull=2) + 
  geom_text(data=dflabs_left, aes(x=x, label=node, y=y), size=3, nudge_x=-0.07, hjust=1) +
  geom_text(data=dflabs_right, aes(x=x, label=node, y=y), size=3, nudge_x=0.07, hjust=0) +
  theme(legend.position = "none")
p




######################################## Grouped ecosystems and pressures #######################################


# Ecosystem gruppering
ec_lookup <- tribble(
  ~EC,                                          ~Navn,                                    ~Gruppe,
  # Pelagiske habitater
  "klfa log norm",                              "Klorofyl a",                             "Pelagiske habitater",
  "iltsvind",                                   "Iltsvind",                               "Pelagiske habitater",
  # Bentiske habitater
  "infralittoral sand",                         "Infralittoral sand",                     "Bentiske habitater",
  "Infralittoral coarse sediment",              "Infralittoral groft sediment",           "Bentiske habitater",
  "Infralittoral mixed sediment",               "Infralittoral blandet sediment",         "Bentiske habitater",
  "Infralittoral mud",                          "Infralittoral mudder",                   "Bentiske habitater",
  "infralittoral Rock and biogenic reef",       "Infralittoral sten og biogene rev",      "Bentiske habitater",
  "Circalittoral sand",                         "Circalittoral sand",                     "Bentiske habitater",
  "Circalittoral coarse sediment",              "Circalittoral groft sediment",           "Bentiske habitater",
  "Circalittoral mixed sediment",               "Circalittoral blandet sediment",         "Bentiske habitater",
  "Circalittoral mud",                          "Circalittoral mudder",                   "Bentiske habitater",
  "Offshore circalittoral sand",                "Offshore circalittoral sand",            "Bentiske habitater",
  "Offshore circalittoral coarse sediment",     "Offshore circalittoral groft sediment",  "Bentiske habitater",
  "Offshore circalittoral mixed sediment",      "Offshore circalittoral blandet sediment","Bentiske habitater",
  "Offshore circalittoral mud",                 "Offshore circalittoral mudder",          "Bentiske habitater",
  # Vigtige habitater = Bentiske habitater
  "rev",                                        "Rev",                                    "Bentiske habitater",
  "Mytilus edulis aquamaps downscaled",         "Blåmuslinger",                           "Bentiske habitater",
  "Zostera",                                    "Ålegræs",                                "Bentiske habitater",
  "saltmarskes",                                "Strandenge",                             "Bentiske habitater",
  # Marine pattedyr
  "marsvin",                                    "Habitater egnet for marsvin",            "Marine pattedyr",
  "Halichoerus grypus aquamaps downscaled",     "Gråsæl",                                 "Marine pattedyr",
  "Phoca vitulina aquamaps downscaled",         "Spættet sæl",                            "Marine pattedyr",
  # Fisk
  "Anguilla anguilla aquamaps downscaled",      "Ål",                                     "Fisk",
  "Clupea harengus aquamaps downscaled",        "Sild",                                   "Fisk",
  "Scomber scombrus aquamaps downscaled",       "Makrel",                                 "Fisk",
  "Pollachius virens aquamaps downscaled",      "Sej",                                    "Fisk",
  "Sprattus sprattus aquamaps downscaled",      "Brisling",                               "Fisk",
  "Belone belone aquamaps downscaled",          "Hornfisk",                               "Fisk",
  "Salmo salar aquamaps downscaled",            "Laks",                                   "Fisk",
  "Platichthys flesus aquamaps downscaled",     "Skrubbe",                                "Fisk",
  "Scophthalmus maximus aquamaps downscaled",   "Pighvar",                                "Fisk",
  "Pleuronectes platessa aquamaps downscaled",  "Rødspætte",                              "Fisk",
  "Pomatoschistus minutus aquamaps downscaled", "Sandkutling",                            "Fisk",
  "Gadus morhua aquamaps downscaled",           "Torsk",                                  "Fisk",
  "Zoarces viviparus aquamaps downscaled",      "Ålekvabbe",                              "Fisk",
  "Myoxocephalus scorpius aquamaps downscaled", "Ulk",                                    "Fisk",
  "Limanda limanda aquamaps downscaled",        "Ising",                                  "Fisk",
  # Fugle
  "fugl alca torda",                            "Alk",                                    "Fugle",
  "fugl melanitta nigra",                       "Sortand",                                "Fugle",
  "fugl somateria mollissima",                  "Ederfugl",                               "Fugle",
  "fugl mergus serrator",                       "Toppet skallesluger",                    "Fugle",
  "fugl gavia arctica",                         "Sortstrubet lom",                        "Fugle",
  "fugl clangula hyemalis",                     "Havlit",                                 "Fugle",
  # Arkæologi og vigtige områder
  "badevand",                                   "Badepladser",                            "Arkæologi og socioøkonomiske områder",
  "fortids",                                    "Arkæologiske steder, fund og vrag",      "Arkæologi og socioøkonomiske områder",
  "skibsvrag",                                  "Skibsvrag",                              "Arkæologi og socioøkonomiske områder",
  "vigtig habs rast",                           "Fritid og turisme",                     "Arkæologi og socioøkonomiske områder"
)

# Navngivne vektorer i samme format som den gamle kode
ecosystem_groups <- tibble::deframe(ec_lookup %>% select(EC, Gruppe))
ecosystem_names  <- tibble::deframe(ec_lookup %>% select(EC, Navn))


##### OBS #### Because Simon is lazy he produced layers with different names between North Sea and EU scenarios
# Pressure gruppering
p_lookup <- tribble(
  ~P,                                                    ~Gruppe,
  # Marint affald
  "Marint affald",                                       "Marint affald",
  # Fritidsfiskeri og jagt
  "Fuglejagt",                                           "Fritidsfiskeri og jagt",
  # Fysisk forstyrrelse af havbunden
  "Råstofindvinding",                                    "Fysisk forstyrrelse af havbunden",
  
  #Lysforurening
  "Lysforurening",                                       "ALAN",
  # Industri, energi og infrastruktur
  "Broer",                                               "Industri, energi og infrastruktur",
  "Havvindmølleparker",                                  "Industri, energi og infrastruktur",
  "Bypass",                                              "Industri, energi og infrastruktur",
  "Kabler",                                              "Industri, energi og infrastruktur",
  "Gasrør",                                              "Industri, energi og infrastruktur",
  "Fyrtårne",                                            "Industri, energi og infrastruktur",
  "Holmene",                                             "Industri, energi og infrastruktur",
  "Klapning",                                            "Industri, energi og infrastruktur",
  "Kystbeskyttelse",                                     "Industri, energi og infrastruktur",
  "Militære øvelsesområder",                             "Industri, energi og infrastruktur",
  # Kemisk forurening
  "Kemisk forurening",                                   "Kemisk forurening",
  "Kontek elektrodeanlæg",                               "Kemisk forurening",
  "Oliespild",                                           "Kemisk forurening",
  # Støj og energi
  "Kontinuerlig støj",                                   "Støj og energi",
  "Impulsiv støj",                                       "Støj og energi",
  "Tilførelse af varme",                                 "Støj og energi",
  # Ikke-hjemmehørende arter
  "Ikke-hjemmehørende arter",                            "Ikke-hjemmehørende arter",
  # Næringsstoffer
  "Vinter DIN",                                          "Næringsstoffer",
  "Vinter DIP",                                          "Næringsstoffer",
  # Rekreative aktiviteter
  "Rekreativ skibstrafik (AIS)",                         "Rekreative aktiviteter",
  "Områder vigtige for fritidsaktiviteter og turisme",   "Rekreative aktiviteter",
  "Fritidsdykning",                                      "Rekreative aktiviteter",
  # Skibsfart og transport
  "Skibstrafik industri og fiskeri (AIS)",               "Skibsfart og transport",
  "Havne - industri",                                    "Skibsfart og transport",
  "Havne - rekreativ sejlads",                           "Skibsfart og transport",
  # Klimaforandringer
  "Temperatur - overflade",                              "Klimaforandringer",
  "Temperatur - bund",                                   "Klimaforandringer",
  "Forsuring - overflade",                               "Klimaforandringer",
  "Forsuring - bund",                                    "Klimaforandringer"
)

pressure_groups <- tibble::deframe(p_lookup)

ec_lookup %>%
  group_by(Gruppe) %>%
  summarise(n = n()) 

# Tilføj kolonnerne til df
df_groups <- df %>%
  left_join(ec_lookup, by = c("Ecosystem" = "EC")) %>%
  rename("ecosystem_grp" = "Gruppe") %>%
  left_join(p_lookup,  by = c("Pressure" = "P")) %>%
  rename("pressure_grp" = "Gruppe") %>%
  mutate(Impact = case_when(
    ecosystem_grp == "Fisk" ~ Impact / 15,
    ecosystem_grp == "Marine pattedyr" ~ Impact / 3,
    ecosystem_grp == "Fugle" ~ Impact / 6,
    .default = Impact))

  
    
    
df_grp <- df_groups %>%
 # filter(ecosystem_grp %in% c("Bentiske habitater","Pelagiske habitater")) %>%
  group_by(ecosystem_grp, pressure_grp) %>%
  summarise(Impact = sum(Impact, na.rm = T), .groups = "drop")


# get the P names in descending order of impact

sort_P_grp <- df_grp %>%
  #filter(ecosystem_grp %in% c("Bentiske habitater","Pelagiske habitater")) %>%
  group_by(pressure_grp) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(pressure_grp)


# get the EC names in descending order of impact

sort_EC_grp <- df_grp %>%
  #filter(ecosystem_grp %in% c("Bentiske habitater","Pelagiske habitater")) %>%
  group_by(ecosystem_grp) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(ecosystem_grp) 


# colours for the plot
# Definer faste farver for hver pressure gruppe
pressure_cols <- c(
  "Klimaforandringer"                      = "#5050FF",
  "Fysisk forstyrrelse af havbunden"                      = "#6BD76B",
  "Næringsstoffer" = "#5DB1DD",
  "Industri, energi og infrastruktur"          = "#466983",
  "Støj og energi"                        = "#BA6338",
  "Skibsfart og transport"       = "#5DB1DD",
  "Rekreative aktiviteter"                    = "#802268",
  "Fritidsfiskeri og jagt"                    = "#F0E685",
  "Kemisk forurening"           =  "tan4",
  "Ikke-hjemmehørende arter"   = "plum",
  "Marint affald"            = "orangered2",
  "ALAN"                  ="darkolivegreen"
)




# Definer faste farver for hver ecosystem gruppe
ecosystem_cols <- c(
  "Marine pattedyr"        = "#D595A7",
  "Fugle"              = "#924822",
  "Fisk"                  = "#B9CCA9CC",
  "Pelagiske habitater" = "#5050FF99",
  "Bentiske habitater"      = "#FAF2C2CC",
  "Vigtige habitater"      = "#A1B1BFCC",
  "Arkæologi og socioøkonomiske områder" = "#7A65A5FF"
)

cols <- c(pressure_cols, ecosystem_cols)

# 3. Lav sankey long format
dfs_grp <- df_grp %>%
  ggsankey::make_long(pressure_grp, ecosystem_grp, value = Impact)

# 4. Sæt node factor levels
node_levels_grp <- rev(c(sort_P_grp, sort_EC_grp))
dfs_grp$node      <- factor(dfs_grp$node,      levels = node_levels_grp)
dfs_grp$next_node <- factor(dfs_grp$next_node, levels = node_levels_grp)

# 5. Beregn label positioner
dflabs_grp <- dfs_grp %>%
  group_by(x, node) %>%
  summarise(value = sum(value, na.rm = T), .groups = "drop") %>%
  group_by(x) %>%
  mutate(pct = paste0(format(100 * value / sum(value, na.rm = T), digits = 1, nsmall = 1, trim = T), "%")) %>%
  arrange(x, value) %>%
  mutate(val_acc = cumsum(value)) %>%
  mutate(rowno = row_number())

dflabs_grp$val0 <- c(0, dflabs_grp$val_acc[1:(length(dflabs_grp$val_acc) - 1)])

dflabs_grp <- dflabs_grp %>%
  mutate(val0 = ifelse(rowno == 1, 0, val0)) %>%
  rowwise() %>%
  mutate(y = (val0 + val_acc) / 2) %>%
  ungroup()

# 6. Markér små segmenter
frac_limit_small <- 0.1

dflabs_grp <- dflabs_grp %>%
  group_by(x) %>%
  mutate(small = ifelse(frac_limit_small > value / sum(value, na.rm = T), T, F)) %>%
  ungroup()

# 7. Tilføj next_x og procent til label-tekst
dflabs_grp <- dflabs_grp %>%
  select(x, node, y, pct, small) %>%
  mutate(
    next_x    = ifelse(x == "pressure_grp", "ecosystem_grp", NA),  # matcher dine kolonnenavne
    next_node = NA,
    value     = NA
  ) %>%
  mutate(node = paste0(node, " (", pct, ")"))

# 8. Split labels i venstre/højre og store/små
dflabs_left_grp  <- dflabs_grp %>% filter(!is.na(next_x), small == FALSE)
dflabs_left2_grp <- dflabs_grp %>% filter(!is.na(next_x), small == TRUE)
dflabs_right_grp <- dflabs_grp %>% filter(is.na(next_x))

# 9. Plot
p_grp <- ggplot(dfs_grp, aes(x = x,
                             next_x    = next_x,
                             node      = node,
                             next_node = next_node,
                             fill      = node,
                             label     = node,
                             value     = value)) +
  geom_alluvial(space      = 0,
                flow.alpha = 0.3,
                node.alpha = 0.6,
                node.color = 1,
                width      = 0.1) +
  theme_void() +
  scale_fill_manual(values = cols, na.value = "#FFFFFF") +
  ggrepel::geom_text_repel(data = dflabs_left2_grp, aes(label = node, y = y),
                           size = 7, direction = "y", nudge_x = -0.5,
                           segment.alpha = 0.5, hjust = 0, force_pull = 2) +
  geom_text(data = dflabs_left_grp,  aes(x = x, label = node, y = y), size = 7, nudge_x = -0.07, hjust = 1) +
  geom_text(data = dflabs_right_grp, aes(x = x, label = node, y = y), size = 7, nudge_x =  0.07, hjust = 0) +
  theme(legend.position = "none")

p_grp

ggsave(filename = "CEA2.0\\EU\\result\\sanky_Europe2025.png",
       plot = p_grp,
       bg = "white",
       height = 16,
       width = 32,
       dpi= 300)



ggsave(filename = "CEA2.0\\NorthSea\\result\\sanky_NorthSea2025.png",
       plot = p_grp,
       bg = "white",
       height = 16,
       width = 32,
       dpi= 300)


ggsave(filename = "CEA2.0\\WaddenSea\\result\\sanky_WaddenSea2025.png",
       plot = p_grp,
       bg = "white",
       height = 16,
       width = 32,
       dpi= 300)


