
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

# Define the master list of all potential treatment groups
treatment_groups <- c(
  "RB1", "RB2", "RB4", "TL1", "TL2", "TL4",
  "TL1+RB1", "TL1+RB3", "TL2+RB2", "TL3+RB1"
)

# Define the group size (number of fish) for each treatment group
get_group_size <- function(group_name) {
  case_when(
    group_name %in% c("RB1", "TL1") ~ 1,
    group_name %in% c("RB2", "TL2", "TL1+RB1") ~ 2,
    group_name %in% c("RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1") ~ 4,
    TRUE ~ NA_integer_ # Default case for safety
  )
}

cat("--- Analysis will be run on all defined treatment groups. ---\n")

# Define base folder paths
base_folder <- "F:/New Preprocessed Data/Foraging/"
bl_file <- "F:/Body_Size/only_F_Trails.xlsx"
output_directory <- "F:/Speed/"

# Create the output directory if it doesn't exist
if (!dir.exists(output_directory)) {
  dir.create(output_directory, recursive = TRUE)
}

# Define a color scheme for the treatment groups for consistency across plots
treatment_colors <- c(
  "RB1" = "#1f77b4", "RB2" = "#ff6B6B", "RB4" = "#E41A1C",
  "TL1" = "#d62728", "TL2" = "#4ECDC4", "TL4" = "#377AB8",
  "TL1+RB1" = "#C792EA", "TL1+RB3" = "#4DAF4A",
  "TL2+RB2" = "#984EA3", "TL3+RB1" = "#FF7F00"
)

#==============================================================================
# STEP 2: LOAD SHARED DATA
#==============================================================================

# Load Body Length (BL) data once for efficiency
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

cat("\n--- Body length data loaded successfully. ---\n")


#==============================================================================
# STEP 3: MASTER DATA PROCESSING
#==============================================================================
# (The processing function remains the same)

process_treatment_group <- function(group_name) {
  cat(paste("--- Processing group:", group_name, "---\n"))
  group_size <- get_group_size(group_name)
  if (is.na(group_size)) {
    warning(paste("Group size not defined for:", group_name, ". Skipping."))
    return(NULL)
  }
  safe_group_name <- str_replace_all(group_name, "\\+", "\\\\+")
  group_pattern <- paste0("^", safe_group_name, "_F\\d+$")
  replicate_folders <- list.dirs(path = base_folder, full.names = TRUE, recursive = FALSE) %>%
    .[str_detect(basename(.), group_pattern)]
  velocity_files <- file.path(replicate_folders, "velocities", "trajectories_velocities.csv")
  velocity_files <- velocity_files[file.exists(velocity_files)]
  if (length(velocity_files) == 0) {
    warning(paste("No velocity files found for group:", group_name))
    return(NULL)
  }
  all_files_for_group_df <- map_dfr(velocity_files, function(file) {
    rep_num <- as.numeric(str_extract(file, "(?<=_F)\\d+"))
    file_identifier <- paste0(group_name, "_F", rep_num)
    bl_value <- bl_data %>%
      filter(`FILE NAME` == file_identifier) %>%
      pull(`Group Mean`)
    if (length(bl_value) == 0 || is.na(bl_value) || length(bl_value) > 1) {
      warning(paste("Missing or duplicate BL value for", file_identifier, ". Skipping file:", file))
      return(NULL)
    }
    df <- read_csv(file, show_col_types = FALSE, progress = FALSE)
    speed_calcs <- map(1:group_size, ~ {
      vx_col <- paste0("fish", .x, "_vx")
      vy_col <- paste0("fish", .x, "_vy")
      sqrt(df[[vx_col]]^2 + df[[vy_col]]^2) / bl_value
    }) %>% 
      set_names(paste0("Fish", 1:group_size)) %>%
      as_tibble()
    speed_calcs %>%
      pivot_longer(cols = everything(), names_to = "Fish", values_to = "Speed") %>%
      mutate(
        treatment = group_name,
        replicate = factor(rep_num)
      )
  })
  return(all_files_for_group_df)
}

# Run the master processing function for all groups
all_data <- map_dfr(treatment_groups, process_treatment_group)
all_data$treatment <- factor(all_data$treatment, levels = treatment_groups)
# Add a group_size column for easier filtering later
all_data <- all_data %>%
  mutate(group_size = get_group_size(treatment))

cat("\n--- All data processed and combined successfully. ---\n\n")

#==============================================================================
# STEP 4: CALCULATE SUMMARY STATISTICS
#==============================================================================
# Note: All stats are calculated for the summary file, but only density is plotted.
cat("--- Calculating summary statistics for pooled treatments... ---\n")

pooled_summary <- all_data %>%
  group_by(treatment, group_size) %>%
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

#==============================================================================
# STEP 5: GENERATE AND SAVE PLOTS
#==============================================================================

# --- PLOT SET 1: Individual Plot for EACH Treatment Group's Replicates ---
cat("--- Generating individual replicate plots for each treatment... ---\n")

for (group in treatment_groups) {
  group_data <- all_data %>% filter(treatment == group)
  
  if(nrow(group_data) > 0) {
    
    # --- NEW: Fix replicate factor ordering for plotting ---
    group_data$replicate <- factor(group_data$replicate, levels = sort(as.numeric(levels(group_data$replicate))))
    
    replicate_plot <- ggplot(group_data, aes(x = Speed, color = replicate)) +
      geom_density(linewidth = 1) +
      labs(
        title = paste("Speed Distributions Across Replicates:", group),
        x = "Speed (BL/sec)", y = "Probability Density", color = "Replicate:"
      ) +
      theme_minimal(base_size = 14) +
      coord_cartesian(xlim = c(0, 18)) +
      scale_x_continuous(limits = c(0, 18), breaks = seq(0, 18, by = 1)) +
      scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, by = 0.1)) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = c(1, 1),      # <-- Set position inside the plot
        legend.justification = c(1, 1), # <-- Anchor from its top-right corner
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
    
    ggsave(
      filename = paste0("Speed_Dist_Replicates_", gsub("\\+", "-", group), ".jpeg"),
      plot = replicate_plot, path = output_directory, width = 8, height = 6, dpi = 300
    )
  }
}
cat("--- Individual plots saved to output directory. ---\n\n")


# --- PLOT SET 2: Pooled Plots, Generated Separately for Each Group Size ---
group_sizes_to_plot <- c(1, 2, 4)
cat("--- Generating pooled plots for each group size... ---\n")

for(current_size in group_sizes_to_plot) {
  
  cat(paste("...Processing plots for Group Size:", current_size, "\n"))
  
  # Filter data for the current group size
  data_for_size <- all_data %>% filter(group_size == current_size)
  
  # Filter colors to only those in the current plot
  treatments_in_plot <- unique(data_for_size$treatment)
  colors_for_plot <- treatment_colors[names(treatment_colors) %in% treatments_in_plot]
  
  if(nrow(data_for_size) > 0) {
    
    # --- Pooled Plot for this group size ---
    pooled_plot <- ggplot(data_for_size, aes(x = Speed, color = treatment)) +
      # Increased line width for better readability
      geom_density(linewidth = 1.5) +
      scale_color_manual(values = colors_for_plot, name = "Treatment Group:") +
      labs(
        title = paste("Pooled Speed Distributions (Group Size", current_size, ")"),
        x = "Speed (BL/sec)", y = "Probability Density"
      ) +
      theme_minimal(base_size = 14) +
      coord_cartesian(xlim = c(0, 18)) +
      scale_x_continuous(limits = c(0, 18), breaks = seq(0, 18, by = 1)) +
      scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, by = 0.1)) +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        # --- FIX: Removed the duplicate legend.position argument ---
        legend.position = c(1, 1),      # <-- Set position inside the plot
        legend.justification = c(1, 1), # <-- Anchor from its top-right corner
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
    
    ggsave(
      filename = paste0("Speed_Dist_All_Treatments_Pooled_Size_", current_size, ".jpeg"),
      plot = pooled_plot, path = output_directory, width = 11, height = 7, dpi = 300
    )
  }
}
cat("--- Pooled plots saved to output directory. ---\n\n")

# --- PLOT SET 3: Pooled Plots, Generated Separately for Each treatment ---
cat("--- Generating pooled plots with stats for each individual treatment... ---\n")

for (group in treatment_groups) {
  
  # Filter the data to get the distribution for the current group
  group_data <- all_data %>% filter(treatment == group)
  
  # Filter the summary stats for the current group
  group_summary <- pooled_summary %>% filter(treatment == group)
  
  # Check if there's data to plot for this group
  if(nrow(group_data) == 0 || nrow(group_summary) == 0) {
    warning(paste("No data found for", group, "- skipping individual pooled plot with stats."))
    next
  }
  
  # Get the specific color for this treatment to use for the density curve
  group_color <- treatment_colors[group]
  
  # Create the plot
  pooled_stat_plot <- ggplot(group_data, aes(x = Speed)) +
    # Draw the main density curve for the treatment
    geom_density(fill = group_color, color = "black", alpha = 0.5, linewidth = 1) +
    
    # Add vertical lines for the summary statistics
    # We map 'color' inside aes() to automatically create a legend
    geom_vline(data = group_summary, aes(xintercept = Mean_Speed, color = "Mean"),
               linetype = "dashed", linewidth = 1.1) +
    geom_vline(data = group_summary, aes(xintercept = Median_Speed, color = "Median"),
               linetype = "dotted", linewidth = 1.1) +
    geom_vline(data = group_summary, aes(xintercept = Mode_Speed, color = "Mode"),
               linetype = "solid", linewidth = 1.1) +
    
    # Manually define the colors for the statistic lines to make them distinct
    scale_color_manual(
      name = "Statistic:",
      values = c("Mean" = "#0072B2", "Median" = "#D55E00", "Mode" = "#009E73")
    ) +
    
    # Add labels and title
    labs(
      title = paste("Pooled Speed Distribution:", group),
      subtitle = paste0(
        "Mean: ", round(group_summary$Mean_Speed, 2),
        ", Median: ", round(group_summary$Median_Speed, 2),
        ", Mode: ", round(group_summary$Mode_Speed, 2)
      ),
      x = "Speed (BL/sec)", y = "Probability Density"
    ) +
    
    # Apply consistent theme
    theme_minimal(base_size = 14) +
    coord_cartesian(xlim = c(0, 18)) +
    scale_x_continuous(limits = c(0, 18), breaks = seq(0, 18, by = 1)) +
    scale_y_continuous(limits = c(0, 2), breaks = seq(0, 2, by = 0.1)) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 11),
      legend.position = c(1,1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
    )
  
  # Save the plot
  ggsave(
    filename = paste0("Speed_Dist_Pooled_Stats_", gsub("\\+", "-", group), ".jpeg"),
    plot = pooled_stat_plot,
    path = output_directory,
    width = 8, height = 6, dpi = 300
  )
}
cat("--- Individual pooled plots with stats saved to output directory. ---\n\n")


#==============================================================================
# STEP 6: DISPLAY AND SAVE SUMMARY STATISTICS
#==============================================================================

cat("--- Summary Statistics for All Pooled Treatments ---\n")
print(pooled_summary, n = Inf)

# --- Save the summary data to a CSV file ---
summary_file_path <- file.path(output_directory, "speed_summary_statistics.csv")
write_csv(pooled_summary, summary_file_path)
cat(paste("\n--- Summary statistics have been saved to:", summary_file_path, "---\n"))

cat("\n--- Analysis complete. ---\n")