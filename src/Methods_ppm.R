
########### Comparing photoacoustic and chromatography flux calculation methods ########### 

library(readr)
library(tidyverse)
library(dplyr)
library(stringr)
library(ggplot2)
library(writexl)
library(ggpubr)
library(ggrepel) 
library(ggpmisc)
library(gridExtra)
library(grid)

# 1. Photoacoustic ppm dataframe ####

# Extracting data from gasera text files 

folder_path <- "data/Gasera/"  # Path to the folder
file_names <- list.files(folder_path, full.names = TRUE)

df_list <- list()  # List to store the dataframes

for (file_name in file_names) {
  # Extract the filename without the full path
  file_name <- basename(file_name)
  
  # Read the file
  file_path <- file.path(folder_path, file_name)  # Construct the full file path
  
  # Reading and creating working dataframe
  a <- readLines(file_path)
  b <- a[-(1:11)]
  c <- as.matrix(str_split(b, "\t"))
  mat <- do.call(rbind, c)
  Mat <- as.data.frame (mat, stringsAsFactors = FALSE)
  new_colnames <- c("Date Time", "CH4_ppm", "CO2_ppm", "H2O_ppm", "N2O_ppm", "NH3_ppm", "Inlet")
  colnames(Mat) <- new_colnames
  
  # Split the first column into two columns
  date_time <- strsplit(Mat[, 1], " ")
  Date <- sapply(date_time, "[", 1)
  Time <- sapply(date_time, "[", 2)
  Mat <- cbind(Date, Time, Mat[, -1])
  
  # Convert columns to numeric
  cols_to_convert <- c(3, 4, 5, 6, 7, 8)
  Mat[, cols_to_convert] <- lapply(Mat[, cols_to_convert], as.numeric)
  
  # Assign a unique name to the dataframe
  df_name <- gsub("\\.", "_", file_name)  # Replace dots with underscores
  df_name <- gsub("-", "_", df_name)  # Replace dashes with underscores
  
  # Extract portions of the file name
  Exp <- substr(file_name, 1, 3)
  Rep <- substr(file_name, 5, 6)
  Return <- substr(file_name, 7, 8)
  Chamber_type <- substr(file_name, 4, 4)
  Time_ID <- substr(file_name, 9, 11)
  
  # Add the portions as new columns to the dataframe
  Mat <- cbind(Exp, Mat, Rep, Return, Chamber_type, Time_ID)
  
  # Add the dataframe Mat to a list of dataframes, each resulting from each measuring file, so then we can merge into a unique dataframe
  df_list[[file_name]] <- Mat
}

# Merge resulting dataframes into a unique one
Gasera_ppm <- bind_rows(df_list)

# Including Time steps column (T0, T1, ...)

# Assigning Time steps:
Gasera_ppm$Time_step <- with(Gasera_ppm, ave(Time, Date, Rep, Chamber_type, FUN = function(x) paste0("T", seq_along(x)-1)))

# Assigning Time in minutes:
Gasera_ppm$Time_mins <- ifelse(
  !(Gasera_ppm$Time_ID %in% c("T12", "T20", "T30")),
  substr(Gasera_ppm$Time_step, 2, 2),
  substr(Gasera_ppm$Time_ID, 2, 3)
)

# Labeling Gasera measurements:
Gasera_ppm$Method <- "Gasera"

write_xlsx(Gasera_ppm, "outputs/Gasera_ppm.csv") # Excel file with emission rates.

# 2. Chromatography ppm dataframe ####

Chrom_ppm <- read.csv("data/CHROM_ppm.csv", fileEncoding="latin1", na.strings=c("","NA")) 

# 3. Methods ppm data frame ####

Methods_ppm <- rbind(Gasera_ppm, Chrom_ppm)

Methods_ppm <- Methods_ppm %>% 
  mutate(ID = paste(Chamber_type, Return, Rep, sep = "_"),
         ID2 = paste(Chamber_type, Return, Rep, Time_mins, sep = "_"),
         ID3 = paste(Chamber_type, Return, Rep, Method, sep = "_"))

Methods_ppm$Time_mins <- as.numeric(Methods_ppm$Time_mins) 

# 4. Compare Methods ####

## 4.1. ppm vs time plots ####

plot_list <- list()

for (i in unique(Methods_ppm$ID)) {
  
ID_df <- subset(Methods_ppm, ID == i) 

ppm_plot <- ggplot(ID_df, aes(x = Time_mins, y = CH4_ppm, colour = Method)) +
  geom_point() +
  
  # Regression lines:
  
  # 1.1 Chromatography excluding 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Chromatography" & !Time_mins %in% c(12, 20, 30)),
    method = "lm", se = FALSE, linetype = "dashed"
  ) +
  
  stat_regline_equation(
    data = subset(ID_df, Method == "Chromatography" & !Time_mins %in% c(12, 20, 30)),
    aes(colour = Method, label = paste('"(dashed) "', "~~", ..eq.label.., "~~','~~", ..rr.label..)),
    label.x.npc = 0.48,
    label.y.npc = 0.30,  # top position
    parse = TRUE
  ) +
  
  # 1.2 Chromatography only at 0, 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Chromatography" & Time_mins %in% c(0, 12, 20, 30)),
    method = "lm", se = FALSE, linetype = "solid"
  ) +
    
  stat_regline_equation(
    data = subset(ID_df, Method == "Chromatography" & Time_mins %in% c(0, 12, 20, 30)),
    aes(colour = Method, label = paste('"(solid) "', "~~", ..eq.label.., "~~','~~", ..rr.label..)),
    label.x.npc = 0.48,
    label.y.npc = 0.22,
    parse = TRUE
  ) +

  # 1.3 Gasera excluding 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Gasera" & !Time_mins %in% c(12, 20, 30)),
    method = "lm", se = FALSE, linetype = "dashed"
  ) +
    
  stat_regline_equation(
    data = subset(ID_df, Method == "Gasera" & !Time_mins %in% c(12, 20, 30)),
    aes(colour = Method, label = paste('"(dashed) "', "~~", ..eq.label.., "~~','~~", ..rr.label..)),
    label.x.npc = 0.48,
    label.y.npc = 0.14,
    parse = TRUE
  ) +
  
  # 1.4 Gasera only at 0, 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Gasera" & Time_mins %in% c(0, 12, 20, 30)),
    method = "lm", se = FALSE, linetype = "solid"
  ) +
  
  stat_regline_equation(
    data = subset(ID_df, Method == "Gasera" & Time_mins %in% c(0, 12, 20, 30)),
    aes(colour = Method, label = paste('"(solid) "', "~~", ..eq.label.., "~~','~~", ..rr.label..)),
    label.x.npc = 0.48,
    label.y.npc = 0.06,
    parse = TRUE
  ) +
  
  labs(x = "Time (min)", y = "[CH4] (ppm)") +
  ggtitle( paste0("Chamber: ", unique(ID_df$Chamber_type),
                  " | Return: ", unique(ID_df$Return),
                  " | Rep: ", unique(ID_df$Rep))) +
  theme_bw() +
  theme(
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.position = c(0.12, 0.83),
    axis.title.y = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10)) 
 
  # remove legend unless ID is one of the chosen
  if (!(i %in% c("M_NR_R1", "P_NR_R1"))) {
    ppm_plot <- ppm_plot + guides(colour = "none")
  }

plot_list[[i]] <- ppm_plot

}

pdf("outputs/Methods_ppm_plots.pdf", width = 15, height = 10)
  
n <- 6  # number of plots per page

for (i in seq(1, length(plot_list), n)) {
  grid.arrange(
    grobs = plot_list[i:min(i+n-1, length(plot_list))],
    ncol = 2, nrow = 3
  )
}

dev.off()

## 4.2. Flux comparison ####  

### 4.2.1. Assigning temperature to each timestep #### 

Field <- read.csv("data/Field_sheet.csv", fileEncoding="latin1", na.strings=c("","NA")) # Field data, chamber temperatures for each gas sample

Field <- Field %>% 
  mutate(ID = paste(Chamber_type, Return, Rep, sep = "_"),
         ID2 = paste(Chamber_type, Return, Rep, Time_mins, sep = "_")) # creating IDs to subset and calculate fluxes

Field$Time_mins <- as.numeric(Field$Time_mins) 

# Merge the Field with Methods_ppm
Methods_ppm <- Methods_ppm %>% 
  left_join(Field %>%  select("ID2", "Temp_chamber", "Chamber_nr", "Water_cm", "Temp_soil", "Rice_perc"), by = "ID2")

# Group by ID, calculate the minimum Time, and store it in new dataframe
min_time_df <- Methods_ppm %>%
  group_by(ID) %>%
  summarize(Time_initial = min(Time))

# Merge the min_time_df with Methods_ppm
Methods_ppm <- merge(Methods_ppm, min_time_df, by = c("ID"))

# Convert "Time" and Time_initial" to POSIXct format and calculate time_diff in seconds for each gas sample
Methods_ppm$Time_initial <- as.POSIXct(Methods_ppm$Time_initial, format = "%H:%M:%S")
Methods_ppm$Time <- as.POSIXct(Methods_ppm$Time, format = "%H:%M:%S")
Methods_ppm$time_diff <- as.numeric(difftime(Methods_ppm$Time, Methods_ppm$Time_initial, units = "secs"))

# Create column with Sample time in minutes:
Methods_ppm$Sample_time_min <- Methods_ppm$time_diff/60

### 4.2.2. Calculating GHG areal density (in mg m-2) #### 

# Splitting into subset dataframes per each Chamber_type & Method case:

# Case 1: Plastic + Gasera - The method returns CH4, N2O and CO2 concentrations in ppm with 16, 44, 44 as molecular weights, respectively.

plastic_gasera <- Methods_ppm %>%
  filter(Chamber_type == "P", Method == "Gasera") %>%
  mutate(
    Chamber_temp_k = Temp_chamber + 273,
    Surface_Area   = 0.129, # Plastic chambers had squared bases of 36 cm per side
    Chamber_Height = 0.72 - (Water_cm/100), # Plastic chambers height = 72 cm, minus the height of water that went into chambers (Water_cm).
    Volume         = Surface_Area * Chamber_Height,
    CH4_density_g_m3 = (16 / (82.0575 * Chamber_temp_k)) * 1e6,
    N2O_density_g_m3 = (44 / (82.0575 * Chamber_temp_k)) * 1e6,
    CO2_density_g_m3 = (44 / (82.0575 * Chamber_temp_k)) * 1e6,
    CH4_byMass_mgm3 = (CH4_density_g_m3 * CH4_ppm) / 1000,
    CH4_byMass_mgm2 = (CH4_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    N2O_byMass_mgm3 = (N2O_density_g_m3 * N2O_ppm) / 1000,
    N2O_byMass_mgm2 = (N2O_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    CO2_byMass_mgm3 = (CO2_density_g_m3 * CO2_ppm) / 1000,
    CO2_byMass_mgm2 = (CO2_byMass_mgm3 * Volume) / Surface_Area # GHG areal density 
)

# Case 2: Plastic + Chromatography - The method returns C-CH4, NN-N2O and C-CO2 concentrations in ppm with 12, 14, 12 as molecular weights, respectively.
    
plastic_chrom <- Methods_ppm %>%
  filter(Chamber_type == "P", Method == "Chromatography") %>%
  mutate(
    Chamber_temp_k = Temp_chamber + 273,
    Surface_Area   = 0.129, # Plastic chambers had squared bases of 36 cm per side
    Chamber_Height = 0.72 - (Water_cm/100), # Plastic chambers height = 72 cm, minus the height of water that went into chambers (Water_cm).
    Volume         = Surface_Area * Chamber_Height,   
    C_density_g_m3 = (12 / (82.0575 * Chamber_temp_k)) * 1e6,
    N_density_g_m3 = (14 / (82.0575 * Chamber_temp_k)) * 1e6,
    CH4_byMass_mgm3 = (C_density_g_m3 * CH4_ppm) / 1000,
    CH4_byMass_mgm2 = (CH4_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    N2O_byMass_mgm3 = (N_density_g_m3 * N2O_ppm) / 1000,
    N2O_byMass_mgm2 = (N2O_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    CO2_byMass_mgm3 = (C_density_g_m3 * CO2_ppm) / 1000,
    CO2_byMass_mgm2 = (CO2_byMass_mgm3 * Volume) / Surface_Area # GHG areal density   
)

# Case 3: Methacrylate + Gasera - The method returns CH4, N2O and CO2 concentrations in ppm with 16, 44, 44 as molecular weights, respectively.

methacrylate_gasera <- Methods_ppm %>%
  filter(Chamber_type == "M", Method == "Gasera") %>%
  mutate(
    Chamber_temp_k    = Temp_chamber + 273, 
    Surface_Area    = pi * (10/100)^2, # Methacrylate chambers had a base diameter = 20 cm
    Chamber_Height  = 0.75 - (Water_cm/100), # Methacrylate chambers height = 75 cm, minus the height of water that went into chambers (Water_cm in Field sheet is already this value).
    Volume          = Surface_Area * Chamber_Height, 
    CH4_density_g_m3 = (16 / (82.0575 * Chamber_temp_k)) * 1e6,
    N2O_density_g_m3 = (44 / (82.0575 * Chamber_temp_k)) * 1e6,
    CO2_density_g_m3 = (44 / (82.0575 * Chamber_temp_k)) * 1e6,
    CH4_byMass_mgm3 = (CH4_density_g_m3 * CH4_ppm) / 1000,
    CH4_byMass_mgm2 = (CH4_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    N2O_byMass_mgm3 = (N2O_density_g_m3 * N2O_ppm) / 1000,
    N2O_byMass_mgm2 = (N2O_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    CO2_byMass_mgm3 = (CO2_density_g_m3 * CO2_ppm) / 1000,
    CO2_byMass_mgm2 = (CO2_byMass_mgm3 * Volume) / Surface_Area # GHG areal density 
  )       

# Case 4: Methacrylate + Chromatography - The method returns C-CH4, NN-N2O and C-CO2 concentrations in ppm with 12, 14, 12 as molecular weights, respectively.

methacrylate_chrom <- Methods_ppm %>%
  filter(Chamber_type == "M", Method == "Chromatography") %>%
  mutate(
    Chamber_temp_k    = Temp_chamber + 273, 
    Surface_Area    = pi * (10/100)^2, # Methacrylate chambers had a base diameter = 20 cm
    Chamber_Height  = 0.75 - (Water_cm/100), # Methacrylate chambers height = 75 cm, minus the height of water that went into chambers (Water_cm in Field sheet is already this value).
    Volume          = Surface_Area * Chamber_Height, 
    C_density_g_m3 = (12 / (82.0575 * Chamber_temp_k)) * 1e6,
    N_density_g_m3 = (14 / (82.0575 * Chamber_temp_k)) * 1e6,
    CH4_byMass_mgm3 = (C_density_g_m3 * CH4_ppm) / 1000,
    CH4_byMass_mgm2 = (CH4_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    N2O_byMass_mgm3 = (N_density_g_m3 * N2O_ppm) / 1000,
    N2O_byMass_mgm2 = (N2O_byMass_mgm3 * Volume) / Surface_Area, # GHG areal density 
    CO2_byMass_mgm3 = (C_density_g_m3 * CO2_ppm) / 1000,
    CO2_byMass_mgm2 = (CO2_byMass_mgm3 * Volume) / Surface_Area # GHG areal density
  )

# Rebuilding the Methods_ppm dataframe considering all GHG areal density calculations within the previous 4 cases:

Methods_ppm <- bind_rows(plastic_gasera, plastic_chrom, methacrylate_gasera, methacrylate_chrom)

### 4.2.3. Calculating GHG flux #### 

Methods_flux <- Methods_ppm %>% # data frame for flux calculation
  dplyr::distinct(ID3, Chamber_type, Return, Rep, Method) %>%  # Creates a data frame with unique values for certain columns
  slice(rep(1:n(), each = 2)) %>%
  mutate(Sampling = rep(c("Short", "Long"), times = nrow(Methods_flux)/2)) 

for (i in unique(Methods_flux$ID3)) {
  
  Methods_sub <- subset(Methods_ppm, ID3 == i) 

    # 1.1 Excluding 12, 20, 30

      if(Methods_flux$Sampling == "Short") {
        
      data_shortTime = subset(Methods_sub, !Time_mins %in% c(12, 20, 30)) # This flux is calculated from the short sampling time (< 10 mins), does not consider alternative models due to too many (>= 6) gas samples.
      
      Methods_flux <- cbind(empty_column1 = NA, Methods_flux)
      new_columns <- paste0("col", 1:20) ## Adds empty columns
      Methods_flux[new_columns] <- NA
      
      colnames(Methods_flux) = c("ID3", "Chamber_type", "Return", "Rep", "Method", "Sampling", 
                                 "CH4_flux_mgm2h", "R2_CH4", "p_CH4", "N2O_flux_mgm2h", "R2_N2O", "p_N2O",
                                 "CO2_flux_mgm2h", "R2_CO2", "p_CO2")
      
      
      
      }
      
      
      
      
      
      
      Methods_flux <- cbind(empty_column1 = NA, Methods_flux)
      new_columns <- paste0("col", 1:20) ## Adds empty columns
      Methods_flux[new_columns] <- NA
      
      colnames(Methods_flux) = c("Code_Nr", "ID", "Date","Plot", "Treatment", "CH4_flux_mgm2h", "R2_CH4",
                            "p_CH4", "N2O_flux_mgm2h", "R2_N2O", "p_N2O", "CO2_flux_mgm2h",
                            "R2_CO2", "p_CO2", "Gas1_flux_mgm2h", "R2_Gas1", "p_Gas1",
                            "Gas2_flux_mgm2h", "R2_Gas2", "p_Gas2", "Gas3_flux_mgm2h", "R2_Gas3",
                            "p_Gas3")
      
    # 1.2 Only at 0, 12, 20, 30

      data_longTime = subset(Methods_sub, Time_mins %in% c(0, 12, 20, 30))

}


