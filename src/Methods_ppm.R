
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

# 1. GASERA ppm data frame ####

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

# Labelling as Gasera measurements:
Gasera_ppm$Method <- "Gasera"

write_xlsx(Gasera_ppm, "outputs/Gasera_ppm.csv") # Excel file with emission rates.

# 2. CHROM ppm data frame ####

Chrom_ppm <- read.csv("data/CHROM_ppm.csv", fileEncoding="latin1", na.strings=c("","NA")) 

# 3. Methods ppm data frame ####

Methods_ppm <- rbind(Gasera_ppm, Chrom_ppm)

Methods_ppm <- Methods_ppm %>% 
  mutate(ID = paste(Chamber_type, Return, Rep, sep = "_"))

Methods_ppm$Time_mins <- as.numeric(Methods_ppm$Time_mins) 

# 4. Compare Methods ####

## 4.1. ppm vs time plots ####

plot_list <- list()

for (i in unique(Methods_ppm$ID)) {
  
ID_df <- subset(Methods_ppm, ID == i) 

ppm_plot <- ggplot(ID_df, aes(x = Time_mins, y = CH4_ppm, colour = Method)) +
  geom_point() +
  
  # Regression lines:
  
  # 1.1 Chromatography (Method == "Chromatography") excluding 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Chromatography" & !Time_mins %in% c(12, 20, 30)),
    method = "lm", se = FALSE, linetype = "dashed"
  ) +
  
  # 1.2 Chromatography only at 0, 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Chromatography" & Time_mins %in% c(0, 12, 20, 30)),
    method = "lm", se = FALSE, linetype = "solid"
  ) +
  
  # 1.3 Gasera excluding 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Gasera" & !Time_mins %in% c(12, 20, 30)),
    method = "lm", se = FALSE, linetype = "dashed"
  ) +
  
  # 1.4 Gasera only at 0, 12, 20, 30
  geom_smooth(
    data = subset(ID_df, Method == "Gasera" & Time_mins %in% c(0, 12, 20, 30)),
    method = "lm", se = FALSE, linetype = "solid"
  ) +
  
  labs(x = "Time (min)", y = "[CH4] (ppm)") +
  ggtitle( paste0("Chamber: ", unique(ID_df$Chamber_type),
                  " | Return: ", unique(ID_df$Return),
                  " | Rep: ", unique(ID_df$Rep))) +
  theme_bw() +
  theme(
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 10),
    legend.position = c(0.87, 0.2),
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

# note: here I need field temperatures


