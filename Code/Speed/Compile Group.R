
#==============================================================================
# STEP 1: INITIAL SETUP
#==============================================================================

# Load necessary libraries
library(ggplot2)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(readxl)
library(stringr)

# --- DEFINE YOUR PARAMETERS HERE ---

# Define the master list of all treatment groups you want to analyze
treatment_groups <- c(
  "RB1", "RB2", "RB4", "TL1", "TL2", "TL4",
  "TL1+RB1", "TL1+RB3", "TL2+RB2", "TL3+RB1"
)

# Define the group size (number of fish) for each treatment group
# This is crucial for correctly calculating speeds.
get_group_size <- function(group_name) {
  case_when(
    group_name %in% c("RB1", "TL1") ~ 1,
    group_name %in% c("RB2", "TL2", "TL1+RB1") ~ 2,
    group_name %in% c("RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1") ~ 4,
    TRUE ~ NA_integer_ # Default case for safety
  )
}

# Define base folder paths
base_folder <- "F:/New Preprocessed Data/Control/"
bl_file <- "F:/Body_Size/only_C_Trails.xlsx"
output_directory <- "F:/Speed/"

# Create the output directory if it doesn't exist
if (!dir.exists(output_directory)) {
  dir.create(output_directory, recursive = TRUE)
}

# Define a color scheme for the treatment groups for consistency across plots
treatment_colors <- c(
  "RB1" = "#1f77b4", "RB2" = "#ff7f0e", "RB4" = "#2ca02c",
  "TL1" = "#d62728", "TL2" = "#9467bd", "TL4" = "#8c564b",
  "TL1+RB1" = "#e377c2", "TL1+RB3" = "#7f7f7f",
  "TL2+RB2" = "#bcbd22", "TL3+RB1" = "#17becf"
)

#==============================================================================
# STEP 2: LOAD SHARED DATA
#==============================================================================

# Load Body Length (BL) data once for efficiency
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

cat("--- Body length data loaded successfully. ---\n")


#==============================================================================
# STEP 3: MASTER DATA PROCESSING FUNCTION
#==============================================================================

#' Process all velocity files for a given treatment group.
#'
#' This function finds all replicate files, reads them, calculates normalized
#' speed for each fish based on the group's size, and returns a tidy data frame.
#'
#' @param group_name The name of the treatment group (e.g., "RB4").
#' @return A tidy data frame with columns: Speed, replicate, treatment.
process_treatment_group <- function(group_name) {
  
  cat(paste("--- Processing group:", group_name, "---\n"))
  
  group_size <- get_group_size(group_name)
  if (is.na(group_size)) {
    warning(paste("Group size not defined for:", group_name, ". Skipping."))
    return(NULL)
  }
  
  # Find all subdirectories for the current group's replicates
  safe_group_name <- str_replace_all(group_name, "\\+", "\\\\+")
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
  
  # Process each file found for this group and combine results
  all_files_for_group_df <- map_dfr(velocity_files, function(file) {
    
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
    
    # Dynamically calculate speed based on group size
    speed_calcs <- map(1:group_size, ~ {
      vx_col <- paste0("fish", .x, "_vx")
      vy_col <- paste0("fish", .x, "_vy")
      sqrt(df[[vx_col]]^2 + df[[vy_col]]^2) / bl_value
    }) %>% 
      set_names(paste0("Fish", 1:group_size)) %>%
      as_tibble()
    
    # Pivot and add metadata
    speed_calcs %>%
      pivot_longer(cols = everything(), names_to = "Fish", values_to = "Speed") %>%
      mutate(
        treatment = group_name,
        replicate = factor(rep_num)
      )
  })
  
  return(all_files_for_group_df)
}

# Run the master processing function for all groups to get one complete dataset
all_data <- map_dfr(treatment_groups, process_treatment_group)

# Ensure 'treatment' column is a factor for correct plotting order
all_data$treatment <- factor(all_data$treatment, levels = treatment_groups)

cat("\n--- All data processed and combined successfully. ---\n\n")


#==============================================================================
# STEP 4: GENERATE AND SAVE PLOTS
#==============================================================================

# --- PLOT 1: Individual Plot for Each Group's Replicates ---

cat("--- Generating individual replicate plots for each group... ---\n")

for (group in treatment_groups) {
  
  # Filter data for the current group
  group_data <- all_data %>% filter(treatment == group)
  
  if(nrow(group_data) > 0) {
    
    replicate_plot <- ggplot(group_data, aes(x = Speed, color = replicate)) +
      geom_density(linewidth = 1) +
      labs(
        title = paste("Speed Distributions Across Replicates:", group),
        x = "Speed (BL/sec)",
        y = "Probability Density",
        color = "Replicate:"
      ) +
      theme_minimal(base_size = 14) +
      scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 1)) +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "right",
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
    
    # Save the plot
    ggsave(
      filename = paste0("Speed_Dist_Replicates_", gsub("\\+", "-", group), ".jpeg"),
      plot = replicate_plot,
      path = output_directory,
      width = 8, height = 6, dpi = 300
    )
    
    # Optional: Print the plot to the RStudio viewer
    # print(replicate_plot)
  }
}

cat("--- Individual plots saved to output directory. ---\n\n")


# --- PLOT 2: Single Overlaid Plot of ALL Individual Replicates ---

cat("--- Generating combined plot for ALL replicates... ---\n")

overlaid_replicates_plot <- ggplot(all_data, aes(x = Speed, group = interaction(treatment, replicate), color = treatment)) +
  geom_density(linewidth = 0.6, alpha = 0.8) +
  scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
  labs(
    title = "Speed Distributions of All Individual Replicates",
    subtitle = "Each line represents one replicate, colored by its treatment group",
    x = "Speed (BL/sec)",
    y = "Probability Density"
  ) +
  theme_minimal(base_size = 14) +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 1)) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )

# Save the plot
ggsave(
  filename = "Speed_Dist_All_Replicates_Overlaid.jpeg",
  plot = overlaid_replicates_plot,
  path = output_directory,
  width = 10, height = 7, dpi = 300
)

print(overlaid_replicates_plot)
cat("--- Combined replicates plot saved to output directory. ---\n\n")


# --- PLOT 3: Single Overlaid Plot of POOLED Data ---

cat("--- Generating combined plot for POOLED treatments... ---\n")

pooled_plot <- ggplot(all_data, aes(x = Speed, color = treatment)) +
  geom_density(linewidth = 1.2) +
  scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
  labs(
    title = "Pooled Speed Distributions Across All Treatments",
    x = "Speed (BL/sec)",
    y = "Probability Density"
  ) +
  theme_minimal(base_size = 14) +
  scale_x_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 1)) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right",
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )

# Save the plot
ggsave(
  filename = "Speed_Dist_All_Treatments_Pooled.jpeg",
  plot = pooled_plot,
  path = output_directory,
  width = 10, height = 7, dpi = 300
)

print(pooled_plot)
cat("--- Pooled treatments plot saved to output directory. ---\n\n")


#==============================================================================
# STEP 5: CALCULATE AND DISPLAY SUMMARY STATISTICS
#==============================================================================

cat("--- Calculating summary statistics for pooled treatments... ---\n")

pooled_summary <- all_data %>%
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

print(pooled_summary, n = Inf)

cat("\n--- Analysis complete. ---\n")