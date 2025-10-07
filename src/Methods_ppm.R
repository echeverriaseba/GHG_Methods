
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
library(writexl)
library(tidyr)
library(rlang)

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
Gasera_ppm$Method <- "Photoacoustic"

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
    data = subset(ID_df, Method == "Photoacoustic" & !Time_mins %in% c(12, 20, 30)),
    method = "lm", se = FALSE, linetype = "dashed"
  ) +
    
  stat_regline_equation(
    data = subset(ID_df, Method == "Photoacoustic" & !Time_mins %in% c(12, 20, 30)),
    aes(colour = Method, label = paste('"(dashed) "', "~~", ..eq.label.., "~~','~~", ..rr.label..)),
    label.x.npc = 0.48,
    label.y.npc = 0.14,
    parse = TRUE
  ) +
  
  # 1.4 Gasera only at 0, 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Photoacoustic" & Time_mins %in% c(0, 12, 20, 30)),
    method = "lm", se = FALSE, linetype = "solid"
  ) +
  
  stat_regline_equation(
    data = subset(ID_df, Method == "Photoacoustic" & Time_mins %in% c(0, 12, 20, 30)),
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
  filter(Chamber_type == "P", Method == "Photoacoustic") %>%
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
  filter(Chamber_type == "M", Method == "Photoacoustic") %>%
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


Methods_flux <- cbind(empty_column1=NA, Methods_flux,empty_column2=NA, empty_column3=NA, empty_column4=NA, empty_column5=NA, empty_column6=NA, empty_column7=NA, empty_column8=NA,
                      empty_column9=NA, empty_column10=NA, empty_column11=NA, empty_column12=NA, empty_column13=NA, empty_column14=NA, empty_column15=NA, empty_column16=NA, empty_column17=NA,
                      empty_column18=NA, empty_column19=NA, empty_column20=NA, empty_column21=NA, empty_column22=NA, empty_column23=NA, empty_column24=NA, empty_column25=NA, empty_column26=NA, 
                      empty_column27=NA, empty_column28=NA, empty_column29=NA, empty_column30=NA, empty_column31=NA, empty_column32=NA, empty_column33=NA, empty_column34=NA, empty_column35=NA, 
                      empty_column24=NA, empty_column25=NA, empty_column26=NA, empty_column15=NA, empty_column16=NA, empty_column17=NA, empty_column18=NA, empty_column19=NA, empty_column20=NA,
                      empty_column36=NA, empty_column37=NA, empty_column38=NA, empty_column39=NA, empty_column40=NA, empty_column41=NA, empty_column42=NA, empty_column43=NA,
                      empty_column44=NA, empty_column45=NA, empty_column46=NA, empty_column47=NA, empty_column48=NA, empty_column49=NA)  

colnames(Methods_flux) = c("Code_Nr", "ID3", "Chamber_type", "Return", "Rep", "Method", "Sampling", "CH4_flux_mgm2h", "R2_CH4", "p_CH4", "N2O_flux_mgm2h", "R2_N2O", "p_N2O",
                           "CO2_flux_mgm2h", "R2_CO2", "p_CO2", "CH4_flux_Alt1", "R2_CH4_Alt1", "p_CH4_Alt1", "CH4_flux_Alt2", "R2_CH4_Alt2", "p_CH4_Alt2", "CH4_flux_Alt3",
                           "R2_CH4_Alt3", "p_CH4_Alt3", "CH4_flux_Alt4", "R2_CH4_Alt4", "p_CH4_Alt4", "CH4_model", "CH4_flux_corrected", "R2_CH4_corrected", "Logic_CH4",
                           "N2O_flux_Alt1", "R2_N2O_Alt1", "p_N2O_Alt1", "N2O_flux_Alt2", "R2_N2O_Alt2", "p_N2O_Alt2", "N2O_flux_Alt3", "R2_N2O_Alt3", "p_N2O_Alt3",
                           "N2O_flux_Alt4", "R2_N2O_Alt4", "p_N2O_Alt4", "N2O_model", "N2O_flux_corrected", "R2_N2O_corrected", "Logic_N2O", "CO2_flux_Alt1", "R2_CO2_Alt1",
                           "p_CO2_Alt1", "CO2_flux_Alt2", "R2_CO2_Alt2", "p_CO2_Alt2", "CO2_flux_Alt3", "R2_CO2_Alt3", "p_CO2_Alt3", "CO2_flux_Alt4", "R2_CO2_Alt4", "p_CO2_Alt4",
                           "CO2_model", "CO2_flux_corrected", "R2_CO2_corrected", "Logic_CO2")

Methods_flux$Code_Nr <- 1:nrow(Methods_flux)

# Loops to fill up new "Methods_flux" data frame 

Gases <- c("CH4", "N2O", "CO2")

for (g in Gases) {
  
  flux_col   <- paste0(g, "_flux_mgm2h")
  R2_col     <- paste0("R2_", g)
  p_col      <- paste0("p_", g)
  model_col  <- paste0(g, "_model")
  flux_corr  <- paste0(g, "_flux_corrected")
  R2_corr    <- paste0("R2_", g, "_corrected")
  logic_col  <- paste0("Logic_", g)
  mass_col   <- paste0(g, "_byMass_mgm2")
  
  flux_alt1   <- paste0(g, "_flux_Alt1")
  R2_alt1     <- paste0("R2_", g, "_Alt1")
  p_alt1      <- paste0("p_", g, "_Alt1")
  
  flux_alt2   <- paste0(g, "_flux_Alt2")
  R2_alt2     <- paste0("R2_", g, "_Alt2")
  p_alt2      <- paste0("p_", g, "_Alt2")
  
  flux_alt3   <- paste0(g, "_flux_Alt3")
  R2_alt3     <- paste0("R2_", g, "_Alt3")
  p_alt3      <- paste0("p_", g, "_Alt3")
  
  flux_alt4   <- paste0(g, "_flux_Alt4")
  R2_alt4     <- paste0("R2_", g, "_Alt4")
  p_alt4      <- paste0("p_", g, "_Alt4")
  
  for (i in 1:length(Methods_flux$ID3)) {
    
    Code_i <- Methods_flux$ID3[i]
    Filt_i <- dplyr::filter(Methods_ppm, Methods_ppm$ID3 == Code_i) 
    
    # 1.1 Short samplings: Excluding 12, 20, 30
    
    data_shortTime = subset(Filt_i, !Time_mins %in% c(12, 20, 30)) # This flux is calculated from the short sampling time (< 10 mins), does not consider alternative models due to too many (>= 6) gas samples.
    
    ## Loop section 1: Flux calculation.
    lm_i <- lm(data_shortTime[[mass_col]]~Time_mins, data=data_shortTime)
    Methods_flux[[flux_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- coef(lm_i)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- summary(lm_i)$r.squared # Returns R2_CH4 for each Code.
    lmp_i <- function (modelobject) {  # Function created to call later the model's p-value
      if (class(modelobject) != "lm") stop("Not an object of class 'lm' ")
      f <- summary(modelobject)$fstatistic
      p <- pf(f[1],f[2],f[3],lower.tail=F)
      attributes(p) <- NULL
      return(p)
    }
    
    Methods_flux[[p_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- lmp_i(lm_i) # Returns p-value for each Code.
    
    # Repeating calculated values in the "corrected columns, to have these and the ones from "Long" samplings in a same column.
    Methods_flux[[flux_corr]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- Methods_flux[[flux_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"]
    Methods_flux[[R2_corr]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] 
    Methods_flux[[model_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- "No corrections"
    Methods_flux[[logic_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Short"] <- "Short samplings have too many timesteps to calculate alt. models"
    
    # 1.2 Long samplings: Only at 0, 12, 20, 30
    
    data_longTime = subset(Filt_i, Time_mins %in% c(0, 12, 20, 30)) # This flux is calculated from the long sampling time (0 - 30 mins), it considers alternative models as there are just 4 gas samples.
    
    ## Loop section 1: Flux calculation.
    lm_j <- lm(data_longTime[[mass_col]]~Time_mins, data=data_longTime)
    Methods_flux[[flux_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- coef(lm_j)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- summary(lm_j)$r.squared # Returns R2_CH4 for each Code.
    
    Methods_flux[[p_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- lmp_i(lm_j) # Returns p-value for each Code.
    
    ## Loop section 2: Flux correction.
    
    ## Fitting 4 alternative "drop-one" models (each one removing one timestep):
    
    ## Alt_1: excluding concentration from time step 0 mins
    Filt_Alt1i <- if(is.na(data_longTime[[mass_col]][1]) == TRUE) {data_longTime} else {data_longTime[-1,]} # Filters excluding one concentration. In case there are NA it doesn't exclude values.
    lm_Alt1i <- lm(Filt_Alt1i[[mass_col]]~Time_mins, data=Filt_Alt1i) # Linear model of these 3 values
    Methods_flux[[flux_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- coef(lm_Alt1i)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- summary(lm_Alt1i)$r.squared # Returns R2_CH4 for each Code.
    Methods_flux[[p_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- lmp_i(lm_Alt1i) # Returns p-value for each Code.
    
    #### Alt_2: excluding concentration from time step 10 mins
    Filt_Alt2i <- if(is.na(data_longTime[[mass_col]][2]) == TRUE) {data_longTime} else {data_longTime[-2,]} # Filters excluding one concentration. In case the value to be excluded is NA it doesn't exclude values
    lm_Alt2i <- lm(Filt_Alt2i[[mass_col]]~Time_mins, data=Filt_Alt2i) # Linear model of these 3 values
    Methods_flux[[flux_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- coef(lm_Alt2i)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- summary(lm_Alt2i)$r.squared # Returns R2_CH4 for each Code.
    Methods_flux[[p_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- lmp_i(lm_Alt2i) # Returns p-value for each Code.
    
    #### Alt_3: excluding concentration from time step 20 mins
    Filt_Alt3i <- if(is.na(data_longTime[[mass_col]][3]) == TRUE) {data_longTime} else {data_longTime[-3,]} # Filters excluding one concentration. In case the value to be excluded is NA it doesn't exclude values
    lm_Alt3i <- lm(Filt_Alt3i[[mass_col]]~Time_mins, data=Filt_Alt3i) # Linear model of these 3 values
    Methods_flux[[flux_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- coef(lm_Alt3i)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- summary(lm_Alt3i)$r.squared # Returns R2_CH4 for each Code.
    Methods_flux[[p_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- lmp_i(lm_Alt3i) # Returns p-value for each Code.
    
    #### Alt_4: excluding concentration from time step 30 mins
    Filt_Alt4i <- if(is.na(data_longTime[[mass_col]][4]) == TRUE) {data_longTime} else {data_longTime[-4,]} # Filters excluding one concentration. In case the value to be excluded is NA it doesn't exclude values
    lm_Alt4i <- lm(Filt_Alt4i[[mass_col]]~Time_mins, data=Filt_Alt4i) # Linear model of these 3 values
    Methods_flux[[flux_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- coef(lm_Alt4i)[2]*60 # Returns CH4_flux_mgm2h for each Code.
    Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- summary(lm_Alt4i)$r.squared # Returns R2_CH4 for each Code.
    Methods_flux[[p_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- lmp_i(lm_Alt4i) # Returns p-value for each Code.
    
    ## Loop section 2.2: Including restrictions in the loop with nested if_else:
    Methods_flux[[flux_corr]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & coef(lm_j)[2] < 0) {0} else 
      if(Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > 0.7) {Methods_flux[[flux_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
        if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
           (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
           (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7)) {0} else 
             if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"])) 
             {Methods_flux[[flux_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
               if ((Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                   (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                   (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                   (coef(lm_Alt1i)[2] > 0)) {Methods_flux[[flux_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
                     if ((Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                         (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                         (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                         (coef(lm_Alt2i)[2] > 0)) {Methods_flux[[flux_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else 
                           if ((Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                               (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                               (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                               (coef(lm_Alt3i)[2] > 0)) {Methods_flux[[flux_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else 
                                 if ((Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                     (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                     (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                     (coef(lm_Alt4i)[2] > 0)) {Methods_flux[[flux_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else 
                                     {0}
    
    ## Column with chosen model:
    Methods_flux[[model_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & coef(lm_j)[2] < 0) {"No flux"} else
      if(Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > 0.7) {"Original"} else
        if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
           (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
           (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7)) {"No flux"} else 
             if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"])) {"Original"} else
                  if ((Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (coef(lm_Alt1i)[2] > 0)) {"Alt. 1"} else
                        if ((Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (coef(lm_Alt2i)[2] > 0)) {"Alt. 2"} else 
                              if ((Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (coef(lm_Alt3i)[2] > 0)) {"Alt. 3"} else
                                    if ((Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                        (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                        (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                        (coef(lm_Alt4i)[2] > 0)) {"Alt. 4"}  else
                                        {"No flux"}
    
    ## Loop section 2.3: Calculating R2 according to the applied correction (if any):
    Methods_flux[[R2_corr]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & coef(lm_j)[2] < 0) {0} else
      if(Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > 0.7) {Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
        if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
           (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
           (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
           (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]))
        {Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
          if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7)
             & (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
             (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7)) 
          {0} else
            if ((Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (coef(lm_Alt1i)[2] > 0)) {Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
                  if ((Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) & 
                      (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (coef(lm_Alt2i)[2] > 0)) {Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
                        if ((Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                            (coef(lm_Alt3i)[2] > 0)) {Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else
                              if ((Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                                  (coef(lm_Alt4i)[2] > 0)) {Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]} else 
                                  {0}
    
    ## Add column with method and rate selection logic:
    Methods_flux[[logic_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] <- if((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
      coef(lm_j)[2] < 0) {"Original model has negative rate and R2 < 0.7"} else
        if (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > 0.7) 
        {"Original model has R2 > 0.7"} else 
          if ((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
              (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) & (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7) &
              (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] < 0.7)) 
          {"No model achieves  R2 > 0.7"} else
            if ((Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                (Methods_flux[[R2_col]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"])) 
            {"Original model achieves the highest R2"} else
              if ((Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                  (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                  (Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                  (coef(lm_Alt1i)[2] > 0)) 
              {"Original model has R2 < 0.7 and Alt. 1 achieves the highest R2 (> 0.7) w/positive rate"} else
                if ((Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                    (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                    (Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) & 
                    (coef(lm_Alt2i)[2] > 0)) 
                {"Original model has R2 < 0.7 and Alt. 2 achieves the highest R2 (> 0.7) w/positive rate"} else 
                  if ((Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                      (coef(lm_Alt3i)[2] > 0)) 
                  {"Original model has R2 < 0.7 and Alt. 3 achieves the highest R2 (> 0.7) w/positive rate"} else 
                    if ((Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt1]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                        (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt2]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                        (Methods_flux[[R2_alt4]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"] > Methods_flux[[R2_alt3]][Methods_flux$ID3 == Code_i & Methods_flux$Sampling == "Long"]) &
                        (coef(lm_Alt4i)[2] > 0)) 
                    {"Original model has R2 < 0.7 and Alt. 4 achieves the highest R2 (> 0.7) w/positive rate"} else 
                    {"Alternative achieves higher R2 but negative rate"}
    
  }
  
}

write_xlsx(Methods_flux, "outputs/Methods_flux.xlsx")

### 4.2.4. Plotting GHG flux #### 

#  RAW REPS (each R1, R2, R3) 
raw_flux <- Methods_flux %>%
  select(Chamber_type, Return, Sampling, Rep, Method,
         CH4_flux_corrected, N2O_flux_corrected, CO2_flux_corrected)

# MEAN per combination 
mean_flux <- raw_flux %>%
  group_by(Chamber_type, Return, Sampling, Method) %>%
  summarise(
    CH4_flux_corrected = mean(CH4_flux_corrected, na.rm = TRUE),
    N2O_flux_corrected = mean(N2O_flux_corrected, na.rm = TRUE),
    CO2_flux_corrected = mean(CO2_flux_corrected, na.rm = TRUE),
    .groups = "drop"
  )

# Pivot both to wide format 
raw_wide <- raw_flux %>%
  pivot_wider(
    names_from = Method,
    values_from = c(CH4_flux_corrected, N2O_flux_corrected, CO2_flux_corrected)
  )

mean_wide <- mean_flux %>%
  pivot_wider(
    names_from = Method,
    values_from = c(CH4_flux_corrected, N2O_flux_corrected, CO2_flux_corrected)
  )

plot_flux_comparison <- function(raw_df, mean_df, gas_label) {
  gas_chrom <- sym(paste0(gas_label, "_Chromatography"))
  gas_gasera <- sym(paste0(gas_label, "_Photoacoustic"))
  
  ggplot() +
    
    #  Repetition points (semi-transparent) 
    geom_point(
      data = raw_df,
      aes(x = !!gas_chrom, y = !!gas_gasera, color = Sampling),
      size = 2.5, alpha = 0.5
    ) +
    
    #  Mean points (solid)
    geom_point(
      data = mean_df,
      aes(x = !!gas_chrom, y = !!gas_gasera, color = Sampling),
      size = 4, alpha = 1
    ) +
    
    # 1:1 reference line
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
    
    # --- Sampling-specific regression lines (based on RAW data) ---
    geom_smooth(
      data = raw_df,
      aes(x = !!gas_chrom, y = !!gas_gasera, color = Sampling),
      method = "lm", se = FALSE, linewidth = 1
    ) +
    
    # Regression equations 
    stat_poly_eq(
      data = raw_df,
      aes(
        x = !!gas_chrom,
        y = !!gas_gasera,
        color = Sampling,
        label = paste(..eq.label.., ..rr.label.., sep = "~~~")
      ),
      formula = y ~ x,
      parse = TRUE,
      label.x.npc = 0.05,
      label.y.npc = c(0.95, 0.85), # slight vertical offset for Short vs Long
      size = 4,
      show.legend = FALSE
    ) +
    
    # Facets and theme 
    facet_grid(Return ~ Chamber_type) +
    theme_bw(base_size = 14) +
    labs(
      x = paste(gas_label, "flux (Chromatography) [mg m⁻² h⁻¹]"),
      y = paste(gas_label, "flux (Photoacoustic) [mg m⁻² h⁻¹]"),
      title = paste("Photoacoustic vs Chromatography –", gas_label)
    ) +
    theme(panel.grid = element_blank())
}

p_ch4 <- plot_flux_comparison(raw_wide, mean_wide, "CH4_flux_corrected")
p_n2o <- plot_flux_comparison(raw_wide, mean_wide, "N2O_flux_corrected")
p_co2 <- plot_flux_comparison(raw_wide, mean_wide, "CO2_flux_corrected")

pdf("outputs/Photoacoustic_vs_Chromatography_fluxes.pdf", width = 9, height = 7)
print(p_ch4)
print(p_n2o)
print(p_co2)
dev.off()