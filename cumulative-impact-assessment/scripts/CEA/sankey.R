library(dplyr)
library(tidyr)
library(ggplot2)
library(ggsankey)
library(readr)


setwd("C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA")
# get the sum of calculated impact for each combination of P (group) and EC (group)

df2 <- readRDS("C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA\\R_scripts\\example_impact_per_EC_P.Rds")
#df_pr_ec <- read_csv("Results_tikta/Results_2025/NorthSea/Contribution_per_ecosystem_component.csv")
#df_pr_press <- read_csv("Results_tikta/Results_2025/NorthSea/Contribution_per_pressure.csv")



###### EUROPE 2025 climate scenarios ####################
df2025 <- read_csv("CEA2.0/EU/Combined_contributions.csv") %>%
  rename("Impact" = "Effect")


#### NORTH SEA 2025 climate scenarios ##############
df2025 <- read_csv("CEA2.0/NorthSea/Combined_contributions_min_max_EU.csv") %>%
  rename("Impact" = "Effect")

##### Wadden SEA 2025 climate scenarios ##########

df2025 <- read_csv("CEA2.0/WaddenSea/Combined_contributions_min_max_EU.csv")%>%
  rename("Impact" = "Effect")

####


df <- df2025

df <- df %>%
  rename("Ecosystem" = "Ecosystem component dataset") %>%
  mutate(Ecosystem = gsub("ECOSYSTEM_","",Ecosystem),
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

cols<- c('#5050FFFF','#CE3D32FF','#749B58FF','#F0E685FF','#466983FF','#BA6338FF',
         '#5DB1DDFF','#802268FF','#6BD76BFF','#D595A7FF','#924822FF','#837B8DFF',
         '#5050FF99',"#F2A193CC","#B9CCA9CC","#FAF2C2CC","#A1B1BFCC" ,"#E3AF97CC",
         "#B5D7EECC","#C291B1CC")

# colours named according to the P / EC they should match

colournames <- sort_P       

# assign names to the colours

names(cols) <- colournames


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
ecosystem_groups <- c(
  # Marine mammals
  "Seals"                                          = "Marine mammals",
  "Small toothed cetaceans"                        = "Marine mammals",
  "Baleen whales"                                  = "Marine mammals",
  "Deep diving toothed cetaceans"                  = "Marine mammals",
  "Turtles"                                        = "Marine mammals",
  
  # Seabirds
  "Breeding birds"                                 = "Seabirds",
  
  # Fish
  "Fish"                                           = "Fish",
  
  # Water column habitats
  "Offshore water column habitat"                  = "Pelagic habitats",
  "Coastal water column habitat"                   = "Pelagic habitats",
  
  # Broad scale benthic habitats
  "Offshore circalittoral sand"                    = "Broad-scale benthic habitats",
  "Offshore circalittoral mud"                     = "Broad-scale benthic habitats",
  "Offshore circalittoral coarse sediment"         = "Broad-scale benthic habitats",
  "Offshore circalittoral mixed sediment"          = "Broad-scale benthic habitats",
  "Circalittoral sand"                             = "Broad-scale benthic habitats",
  "Circalittoral mud"                              = "Broad-scale benthic habitats",
  "Circalittoral coarse sediment"                  = "Broad-scale benthic habitats",
  "Circalittoral mixed sediment"                   = "Broad-scale benthic habitats",
  "Infralittoral sand"                             = "Broad-scale benthic habitats",
  "Infralittoral mud"                              = "Broad-scale benthic habitats",
  "Infralittoral coarse sediment"                  = "Broad-scale benthic habitats",
  "Infralittoral mixed sediment"                   = "Broad-scale benthic habitats",
  "Seagrasses"                                     = "Broad-scale benthic habitats",
  "Saltmarshes"                                    = "Broad-scale benthic habitats",
  "Offshore circalittoral rock and biogenic reef"  = "Broad-scale benthic habitats",
  "Circalittoral rock and biogenic reef"           = "Broad-scale benthic habitats",
  "Infralittoral rock and biogenic reef"           = "Broad-scale benthic habitats",
  "Bathyal seabed"                                 = "Broad-scale benthic habitats",
  "Abyssal seabed"                                 = "Broad-scale benthic habitats",
  "Seamounts"                                      = "Broad-scale benthic habitats",
  "Cold water corals and other coralligenous formations" = "Broad-scale benthic habitats"
  
  
)

##### OBS #### Because Simon is lazy he produced layers with different names between North Sea and EU scenarios
# Pressure gruppering
pressure_groups <- c(
  # Climate
  "Surface temperature"                               = "Climate change",
  "Bottom temperature"                                = "Climate change",
  "Surface pH"                                        = "Climate change",
  "Bottom pH"                                         = "Climate change",
  
  # Fishing
  "Extraction of species: fish and shellfish (catch)" = "Fishing",
  "Pelagic towed gears"                               = "Fishing",
  "bottom touching mobile gears"                      = "Fishing",
  #"Bottom touching mobile gears"                      = "Fishing", # FOR NORTH SEA
  
  
  # Physical habitat disturbance
  "Physical damage to marine habitats"                = "Physical habitat disturbance",
  "Physical loss"                                     = "Physical habitat disturbance",
  
  # Pollution
  "Contamination by synthetic compounds"              = "Pollutants",
  "Nutrient and organic matter enrichment"            = "Nutrients",
  
  # Species disturbance
  "Disturbance of species due to human presence"      = "Other disturbance due to human presence",
  "Non-indigenous species"                            = "Non-indigenous species",
  
  # Noise
  "Continous anthropogenic sound"                      = "Noise"
  #"Continous anthropeginc sound"                       = "Noise" # FOR NORTH SEA
)

# Tilføj kolonnerne til df
df <- df %>%
  mutate(
    ecosystem_grp = ecosystem_groups[Ecosystem],
    pressure_grp  = pressure_groups[Pressure]
  )

df_grp <- df %>%
  group_by(ecosystem_grp, pressure_grp) %>%
  summarise(Impact = sum(Impact, na.rm = T), .groups = "drop")


# get the P names in descending order of impact

sort_P_grp <- df_grp %>%
  group_by(pressure_grp) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(pressure_grp)


# get the EC names in descending order of impact

sort_EC_grp <- df_grp %>%
  group_by(ecosystem_grp) %>%
  summarise(I=sum(Impact,na.rm=T),.groups="drop") %>%
  arrange(desc(I)) %>%
  pull(ecosystem_grp)


# colours for the plot
# Definer faste farver for hver pressure gruppe
pressure_cols <- c(
  "Climate change"                      = "#5050FF",
  "Fishing"                      = "#6BD76B",
  "Physical habitat disturbance" = "#5DB1DD",
  "Other disturbance due to human presence"          = "#466983",
  "Noise"                        = "#BA6338",
  "Non-indigenous species"       = "#5DB1DD",
  "Pollutants"                    = "#802268",
  "Nutrients"                    = "#F0E685"
)




# Definer faste farver for hver ecosystem gruppe
ecosystem_cols <- c(
  "Marine mammals"        = "#D595A7",
  "Seabirds"              = "#924822",
  "Fish"                  = "#B9CCA9CC",
  "Pelagic habitats" = "#5050FF99",
  "Broad-scale benthic habitats"      = "#FAF2C2CC"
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


