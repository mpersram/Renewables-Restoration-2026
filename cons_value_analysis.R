#### Conservation Value Analysis ####
# Maya Persram 2026


# Anticipating spatial conflicts between future renewable energy development
#and restoration priorities for Southern Mountain Caribou in British Columbia

# Code for section 2.4 in Methods
# Quantifying potential conflict between renewable energy development and restoration priorities


#### Notes ####

# This analysis was done in Rstudio using  R version 4.3.2 (2023-10-31 ucrt) - "Eye Holes"
# Platform: Windows (64-bit)

# you need to download the "data" folder in the GitHub repo
# please replace paths with where files are located on your system
# file names in the code are same as those in the "data" folder


# list of alternate future scenarios
# - s1: current habitat conditions (Current)
# - s2: buildout of renewable energy projects in "high-priority" areas (Energy)
# - s3: linear restoration candidates in "high-priority" areas (Restoration)
# - s4: both renewable buildout and linear restoration in "high-priority" areas (Combined)


# list of herds
# - 1: Burnt Pine/Kennedy Siding
# - 2: Klinse-Za
# - 3: Quintette
# - 4: Narraway
# - 5: Scott


#### Extracting Conservation Value Scores ####


#extract pixel scores for each herd under each scenario
#use high/medium/low polygon raster

#load packages
library(terra)
library(raster)

#load in scenario rasters
rankmap_files <- c("/Zrun_01-07_s1_current.tif", 
                   "/Zrun_01-07_s2_energy.tif", 
                   "/Zrun_01-07_s3_restoration.tif",
                   "/Zrun_01-07_s4_combined.tif")

#list of herd range rasters limited to high-priority areas
herd_rasters <- c("/herd1_p3.tif", 
                  "/herd2_p3.tif", 
                  "/herd3_p3.tif", 
                  "/herd4_p3.tif", 
                  "/herd5_p3.tif")

#column names for the alternate scenarios
rankmap_names <- c("s1", "s2", "s3", "s4")
#make list for results
summed_values_by_herd <- list()

#loop analysis 
for (herd_file in herd_rasters) {
  cat("Processing", basename(herd_file), "\n")
  herd_raster <- raster(herd_file)
  summed_values <- numeric(length(rankmap_files))
    #each scenario raster
  for (i in seq_along(rankmap_files)) {
    rankmap_raster <- raster(rankmap_files[i])
    rankmap_resampled <- resample(rankmap_raster, herd_raster, method = "bilinear")  
    masked_rankmap <- mask(rankmap_resampled, herd_raster)
    summed_values[i] <- cellStats(masked_rankmap, stat = "sum", na.rm = TRUE)
  }
    #store the result
  summed_values_by_herd[[basename(herd_file)]] <- summed_values
}

#make dataframe
consvalue <- data.frame(
  herd = names(summed_values_by_herd),
  do.call(rbind, summed_values_by_herd)
)
colnames(consvalue) <- c("herd", rankmap_names)
#write csv to save data


#now we have the values for each pixel in the high-priority areas of each herd
#calculate the changes in values for each scenario
#and net difference between s2 (Energy) and s3 (Restoration)

#calculate percent changes
energy      <- (consvalue$s2 - consvalue$s1) / consvalue$s1 * 100
restoration <- (consvalue$s3 - consvalue$s1) / consvalue$s1 * 100
combined       <- (consvalue$s4 - consvalue$s1) / consvalue$s1 * 100
net         <- energy + restoration

consvaluechange <- data.frame(
  herd        = consvalue$herd,
  energy      = energy,
  restoration = restoration,
  combined       = combined,
  net         = net
)

#write csv to save data



#
#### Make the Conservation Value Changes Graph ####
#

#packages
library(ggplot2)
library(tidyr)
library(dplyr)

#load your data if starting new session
consvaluechange <- read.csv("/consvaluechange.csv")

#convert to long format for plotting the bars
cv_long <- pivot_longer(
  consvaluechange,
  cols = c(energy, restoration, combined),
  names_to = "scenario",
  values_to = "CV"
)

#set factor levels for desired bar order
cv_long$scenario <- recode(cv_long$scenario,
                           energy = "Energy",
                           restoration = "Restoration",
                           combined = "Combined")
cv_long$scenario <- factor(cv_long$scenario,
                           levels = c("Energy", "Restoration", "Combined"))

herd_labels <- c(
  "herd1_p3.tif" = "BPKS",
  "herd2_p3.tif"  = "Klinse-Za",
  "herd3_p3.tif"  = "Narraway",
  "herd4_p3.tif"  = "Quintette",
  "herd5_p3.tif"   = "Scott"
)

#plot
consvalfig <- ggplot(cv_long, aes(x = herd, y = CV, fill = scenario)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_y_continuous(limits = c(-30, 45), breaks = seq(-30, 45, by = 15)) +
  scale_x_discrete(labels = herd_labels) +
  
  geom_hline(aes(yintercept = 0), color = "#000000", linetype = "solid", linewidth = 0.4) +
  
  #add net line per herd
  geom_segment(data = cv_highchange,
               aes(x = as.numeric(factor(herd)) + 0.135,   # start of Combined bar
                   xend = as.numeric(factor(herd)) + 0.335, # end of Combined bar
                   y = net, yend = net, color = "Net Difference"),
               inherit.aes = FALSE,
               linewidth = 0.6) +
  
  #custom colors for bars
  scale_fill_manual(values = c(
    "Energy" = "#8FB2DB",
    "Restoration" = "#98B369",
    "Combined" = "#F0DE83"
  )) +
  
  scale_color_manual(
    values = c("Net Difference" = "#000000"),
    guide = guide_legend(order = 2)) +
  
  guides(fill = guide_legend(order = 1),  # fill legend first
         color = guide_legend(override.aes = list(linetype = 1, shape = NA))) + 
  
  #axis and theme settings
  labs(x = "SMC Central Group Herds", 
       y = "Change in Summed Conservation Value (%)", 
       fill = "Alternative Scenario",
       color = NULL) +
  
  theme_classic() +
  
  theme(legend.position = "none") + 
  
  theme(
    text = element_text(family = "sans", size = 10, colour = "#000000"),
    axis.title = element_text(size = 10, colour = "#000000"),
    axis.text = element_text(size = 9, colour = "#000000")
  )

#view plot
consvalfig

#export plot


# Please contact Maya with any questions (maya.persram@outlook.com)