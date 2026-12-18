#plots speed distribution across replicates : Group size 2

# Load libraries
library(ggplot2)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(readxl)

# --- MODIFICATION 1: Define group name for easy changes ---
group_name <- "TL2" # Changed to the group of 2 name

# Define file paths
# Define input file paths using the specified replicate numbers
# !!! IMPORTANT: Update the replicate numbers for your new group !!!
replicate_numbers <- setdiff(1:14, c(12)) 
folder_paths <- sprintf("F:/New Preprocessed Data/Control/%s_C%d/velocities/", group_name, replicate_numbers)
bl_file <- "F:/Body_Size/only_C_Trails.xlsx"

# Read Body Length data
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

# List all velocity files
velocity_files <- list.files(path = folder_paths,
                             pattern = "trajectories_velocities.csv",
                             full.names = TRUE)

# Function to process each file
process_file <- function(file) {
  rep_num <- as.numeric(gsub(".*_C(\\d+).*", "\\1", file))
  
  # Create the identifier to match the "FILE NAME" column (e.g., "RB2_C1")
  file_identifier <- paste0(group_name, "_C", rep_num)
  
  bl_value <- bl_data %>%
    filter(`FILE NAME` == file_identifier) %>%
    pull(`Group Mean`)
  
  if (length(bl_value) == 0 || is.na(bl_value)) {
    warning(paste("Missing or NA BL value for replicate", rep_num, "(", file_identifier, "). Skipping file:", file))
    return(NULL)
  }
  
  df <- read_csv(file, show_col_types = FALSE) %>%
    # --- MODIFIED FOR GROUP SIZE 2 ---
    # Calculate speed for the first two fish
    mutate(
      TL1 = sqrt(fish1_vx^2 + fish1_vy^2) / bl_value,
      TL2 = sqrt(fish2_vx^2 + fish2_vy^2) / bl_value
    ) %>%
    # Select the two new speed columns
    select(TL1, TL2) %>%
    # This pivot_longer still works perfectly to standardize the data format
    pivot_longer(cols = everything(), names_to = "Fish", values_to = "Speed") %>%
    mutate(rep = factor(rep_num))
  
  return(df)
}

# Process all files and combine the data
all_speed_data <- map_dfr(velocity_files, process_file)

# Define color scheme 
# (This has 14 colors, adjust if your replicate count for this group is different)
color_scheme <- c(
  "1" = "blue", "2" = "orange2", "3" = "chartreuse3", "4" = "brown3", "5" = "purple1",
  "6" = "darkgreen", "7" = "hotpink1", "8" = "gray40", "9" = "gold2", "10" = "cyan2",
  "11" = "red3", "12" = "darkorchid3", "13" = "olivedrab3"
  # --- 13 New colors added below ---
  #"14" = "deepskyblue3", "15" = "sienna3", "16" = "darkmagenta", "17" = "yellowgreen",
  #"18" = "deeppink3", "19" = "goldenrod", "20" = "slategray", "21" = "turquoise4",
  #"22" = "maroon", "23" = "aquamarine3", "24" = "firebrick", "25" = "darkslateblue",
  #"26" = "darkkhaki"
)

# Ensure 'rep' column is treated as a factor with correct levels for plotting
# This line is correctly written to be dynamic, no changes needed
all_speed_data$rep <- factor(all_speed_data$rep, levels = replicate_numbers)

# Plot
combined_speed <- ggplot(all_speed_data, aes(x = Speed, color = rep)) +
  geom_density(linewidth = 1) +
  scale_color_manual(values = color_scheme, guide = guide_legend(ncol = 2), name = "Replicates:") +
  labs(
    title = paste("Speed Distributions (BL/sec) Across Replicates :", group_name),
    x = "Speed (BL/sec)",
    y = "Probability Density"
  ) +
  theme_minimal() +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 1)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) +
  theme(
    legend.position.inside = c(0.85, 0.55),
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.5),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    plot.title = element_text(hjust = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8)
  )

# Display plot
print(combined_speed)

# Calculate mode (peak of density) and median per replicate
# No changes needed here, this works on the standardized final dataframe
speed_summary <- all_speed_data %>%
  group_by(rep) %>%
  summarise(
    Median_Speed = median(Speed, na.rm = TRUE),
    Mode_Speed = {
      d <- density(Speed, na.rm = TRUE, na.action="na.omit")
      d$x[which.max(d$y)]
    },
    .groups = 'drop'
  )

# Print the summary table (using n=Inf to ensure all rows are always printed)
print(speed_summary, n = Inf)
output_directory <- "F:/Speed/"
ggsave(paste0(output_directory, "TL2_polarization_pooled.jpeg"), pooled_plot, width = 7, height = 5)