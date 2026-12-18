#plots POOLED speed distribution across ALL treatments

# Load libraries
library(ggplot2)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(readxl)
library(stringr)

# --- STEP 1: Define all treatment groups and base file paths ---
treatment_groups <- c("RB1", "RB2", "RB4", "TL1", "TL1+RB1", "TL1+RB3", 
                      "TL2", "TL2+RB2", "TL3+RB1", "TL4")
output_directory <- "F:/Speed/"

base_folder <- "F:/New Preprocessed Data/Control/"
bl_file <- "F:/Body_Size/only_C_Trails.xlsx"

# --- STEP 2: Load Body Length data once ---
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

# --- STEP 3: Create a function to process all files for a single treatment group ---
process_treatment_group <- function(group_name) {
  
  # Find all subdirectories for the current group's replicates (e.g., "TL4_F1", "TL4_F2", etc.)
  # Escape special characters like '+' in the group name for the pattern
  safe_group_name <- gsub("\\+", "\\\\+", group_name)
  group_pattern <- paste0("^", safe_group_name, "_C\\d+$")
  replicate_folders <- list.dirs(path = base_folder, full.names = TRUE, recursive = FALSE) %>%
    .[str_detect(basename(.), group_pattern)]
  
  # Find the velocity file within each valid replicate folder
  velocity_files <- file.path(replicate_folders, "velocities", "trajectories_traj_velocities.csv")
  velocity_files <- velocity_files[file.exists(velocity_files)]
  
  if (length(velocity_files) == 0) {
    warning(paste("No velocity files found for group:", group_name))
    return(NULL)
  }
  
  # Process each file found for this group
  all_files_for_group_df <- map_dfr(velocity_files, function(file) {
    
    # Extract replicate number from the folder path
    rep_num <- as.numeric(str_extract(file, "(?<=_C)\\d+"))
    file_identifier <- paste0(group_name, "_C", rep_num)
    
    bl_value <- bl_data %>%
      filter(`FILE NAME` == file_identifier) %>%
      pull(`Group Mean`)
    
    if (length(bl_value) == 0 || is.na(bl_value) || length(bl_value) > 1) {
      warning(paste("Missing or duplicate BL value for", file_identifier, ". Skipping file:", file))
      return(NULL)
    }
    
    df <- read_csv(file, show_col_types = FALSE, progress = FALSE)
    
    # --- This is the key part: handle different numbers of fish per group ---
    # We create a temporary dataframe 'processed_df' based on the group name
    
    # Group Size 1
    if (group_name %in% c("RB1", "TL1")) {
      processed_df <- df %>% 
        mutate(Fish1 = sqrt(fish1_vx^2 + fish1_vy^2) / bl_value) %>%
        select(Fish1)
    } 
    # Group Size 2
    else if (group_name %in% c("RB2", "TL2", "TL1+RB1")) {
      processed_df <- df %>% 
        mutate(Fish1 = sqrt(fish1_vx^2 + fish1_vy^2) / bl_value,
               Fish2 = sqrt(fish2_vx^2 + fish2_vy^2) / bl_value) %>%
        select(Fish1, Fish2)
    }
    # Group Size 4
    else if (group_name %in% c("RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1")) {
      processed_df <- df %>% 
        mutate(Fish1 = sqrt(fish1_vx^2 + fish1_vy^2) / bl_value,
               Fish2 = sqrt(fish2_vx^2 + fish2_vy^2) / bl_value,
               Fish3 = sqrt(fish3_vx^2 + fish3_vy^2) / bl_value,
               Fish4 = sqrt(fish4_vx^2 + fish4_vy^2) / bl_value) %>%
        select(Fish1, Fish2, Fish3, Fish4)
    } else {
      warning("Group name not recognized for processing: ", group_name)
      return(NULL)
    }
    
    # Pivot and add metadata
    processed_df %>%
      pivot_longer(cols = everything(), names_to = "Fish", values_to = "Speed") %>%
      mutate(
        treatment = group_name,
        replicate = factor(rep_num)
      )
  })
  
  return(all_files_for_group_df)
}

# --- STEP 4: Run the processing for all treatment groups and combine ---
all_pooled_data <- map_dfr(treatment_groups, process_treatment_group)

# --- STEP 5: Create a color scheme for the treatment groups ---
# Ensure you have a color for each group
treatment_colors <- c(
  "RB1" = "#1f77b4", "RB2" = "#ff7f0e", "RB4" = "#2ca02c",
  "TL1" = "#d62728", "TL2" = "#9467bd", "TL4" = "#8c564b",
  "TL1+RB1" = "#e377c2", "TL1+RB3" = "#7f7f7f",
  "TL2+RB2" = "#bcbd22", "TL3+RB1" = "#17becf"
)

# Ensure 'treatment' column is a factor for correct plotting order
all_pooled_data$treatment <- factor(all_pooled_data$treatment, levels = treatment_groups)

# --- STEP 6: Create the pooled plot ---
pooled_plot <- ggplot(all_pooled_data, aes(x = Speed, color = treatment)) +
  geom_density(linewidth = 0.9) +
  scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
  labs(
    title = "Pooled Speed Distributions Across All Treatments",
    x = "Speed (BL/sec)",
    y = "Probability Density"
  ) +
  theme_minimal(base_size = 14) +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 1)) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.2, face = "bold"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )

print(pooled_plot)

# --- STEP 7: Calculate summary statistics for each POOLED treatment group ---
pooled_summary <- all_pooled_data %>%
  group_by(treatment) %>%
  summarise(
    Median_Speed = median(Speed, na.rm = TRUE),
    Mode_Speed = {
      d <- density(Speed, na.rm = TRUE)
      d$x[which.max(d$y)]
    },
    Mean_Speed = mean(Speed, na.rm = TRUE),
    SD_Speed = sd(Speed, na.rm = TRUE),
    .groups = 'drop'
  )

print("--- Summary Statistics for Pooled Treatments ---")
print(pooled_summary, n = Inf)
ggsave(paste0(output_directory, "TL2+RB2_polarization_pooled.jpeg"), pooled_plot, width = 7, height = 5)