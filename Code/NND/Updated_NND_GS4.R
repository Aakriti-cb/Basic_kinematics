
#==============================================================================
# STEP 1: INITIAL SETUP
#==============================================================================

# Required Libraries
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)
library(readxl)
library(stringr)

# --- DEFINE YOUR G4 TREATMENT GROUPS HERE ---
treatment_groups <- c(
  "RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1"
)

# Define base folder paths
base_folder <- "F:/New Preprocessed Data/Foraging/"
bl_file <- "F:/Body_Size/only_F_Trails.xlsx"
output_dir_nnd <- "F:/NND/"
output_dir_pwd <- "F:/PWD/"

# Define a color scheme for the comparative plots
treatment_colors <- c(
  "RB4" = "#2ca02c", "TL4" = "#8c564b", "TL1+RB3" = "#7f7f7f", 
  "TL2+RB2" = "#bcbd22", "TL3+RB1" = "#17becf"
)

#==============================================================================
# STEP 2: HELPER FUNCTIONS & DATA LOADING
#==============================================================================

# Function to calculate NND and PWD for 4 fish
calculate_distances <- function(data) {
  distances <- data.frame(
    d1 = sqrt((data$fish1_x - data$fish2_x)^2 + (data$fish1_y - data$fish2_y)^2),
    d2 = sqrt((data$fish1_x - data$fish3_x)^2 + (data$fish1_y - data$fish3_y)^2),
    d3 = sqrt((data$fish1_x - data$fish4_x)^2 + (data$fish1_y - data$fish4_y)^2),
    d4 = sqrt((data$fish2_x - data$fish3_x)^2 + (data$fish2_y - data$fish3_y)^2),
    d5 = sqrt((data$fish2_x - data$fish4_x)^2 + (data$fish2_y - data$fish4_y)^2),
    d6 = sqrt((data$fish3_x - data$fish4_x)^2 + (data$fish3_y - data$fish4_y)^2)
  )
  nnd <- apply(distances, 1, min, na.rm = TRUE)
  pwd <- as.vector(as.matrix(distances))
  return(list(nnd = nnd, pwd = pwd))
}

# Function to calculate mode
calculate_mode <- function(x) {
  dens <- density(x, na.rm = TRUE)
  dens$x[which.max(dens$y)]
}

# Load Body Length (BL) data
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

cat("--- Body length data loaded successfully. ---\n\n")

# Initialize lists to store data for the final comparative plots
all_nnd_data_list <- list()
all_pwd_data_list <- list()

#==============================================================================
# STEP 3: PROCESS EACH TREATMENT GROUP INDIVIDUALLY
#==============================================================================

for (group_name in treatment_groups) {
  
  cat(paste("--- Processing Treatment:", group_name, "---\n"))
  
  # Find all replicate folders for the current group
  safe_group_name <- str_replace_all(group_name, "\\+", "\\\\+")
  directory_pattern <- paste0("^", safe_group_name, "_F\\d+$")
  replicate_folders <- list.dirs(path = base_folder, full.names = TRUE, recursive = FALSE) %>%
    .[str_detect(basename(.), directory_pattern)]
  
  file_names <- file.path(replicate_folders, "positions", "trajectories_positions.csv")
  file_names <- file_names[file.exists(file_names)]
  
  if (length(file_names) == 0) {
    warning(paste("No position files found for group:", group_name, ". Skipping."))
    next
  }
  
  # Initialize lists to store plots and data FOR THIS GROUP
  nnd_plots <- list()
  pwd_plots <- list()
  nnd_data <- list()
  pwd_data <- list()
  
  # Loop through each file to process
  for (file in file_names) {
    replicate_id <- as.numeric(gsub(".*_F(\\d+).*", "\\1", file))
    if (is.na(replicate_id)) next
    
    file_identifier <- paste0(group_name, "_F", replicate_id)
    bl_value <- bl_data %>% filter(`FILE NAME` == file_identifier) %>% pull(`Group Mean`)
    if (length(bl_value) == 0 || is.na(bl_value)) next
    
    data <- read_csv(file, show_col_types = FALSE) %>% na.omit()
    
    distances <- calculate_distances(data)
    nnd <- distances$nnd / bl_value
    pwd <- distances$pwd / bl_value
    
    nnd_data[[as.character(replicate_id)]] <- nnd
    pwd_data[[as.character(replicate_id)]] <- pwd
    
    # Create NND histogram plot
    nnd_plots[[as.character(replicate_id)]] <- ggplot(data.frame(distance = nnd), aes(x = distance)) +
      geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
      geom_density(color = "royalblue", linewidth = 1) +
      labs(title = paste(group_name, "NND: Replicate", replicate_id), x = "NND (BL)", y = "Density") +
      theme_minimal() + coord_cartesian(xlim = c(0, 20), ylim = c(0,1.75)) +
      theme(
        legend.position = c(1, 1),      # <-- Set position inside the plot
        legend.justification = c(1, 1), # <-- Anchor from its top-right corner
        panel.border = element_rect(color = "black", fill = NA))
    
    # Create PWD histogram plot
    pwd_plots[[as.character(replicate_id)]] <- ggplot(data.frame(distance = pwd), aes(x = distance)) +
      geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
      geom_density(color = "royalblue", linewidth = 1) +
      labs(title = paste(group_name, "PWD: Replicate", replicate_id), x = "PWD (BL)", y = "Density") +
      theme_minimal() + coord_cartesian(xlim = c(0, 20), ylim = c(0,1)) +
      theme(
        legend.position = c(1, 1),      # <-- Set position inside the plot
        legend.justification = c(1, 1), # <-- Anchor from its top-right corner
        panel.border = element_rect(color = "black", fill = NA))
  }
  
  if (length(nnd_data) == 0) {
    cat(paste("--- No valid data processed for", group_name, ". Skipping plot generation. ---\n\n"))
    next
  }
  
  # --- Create and save all original plot types for the current treatment ---
  
  # 1. Replicate Grid Plots
  # MODIFICATION: Sort the plot lists by replicate number before creating the grid
  nnd_plot_names <- names(nnd_plots)
  pwd_plot_names <- names(pwd_plots)
  
  nnd_order <- sort(as.numeric(nnd_plot_names))
  pwd_order <- sort(as.numeric(pwd_plot_names))
  
  final_nnd_layout <- wrap_plots(nnd_plots[as.character(nnd_order)], ncol = 3)
  final_pwd_layout <- wrap_plots(pwd_plots[as.character(pwd_order)], ncol = 3)
  
  # 2. Overlaid Replicates Plots
  nnd_plot_df <- purrr::map_dfr(nnd_data, ~data.frame(distance = .x), .id = "replicate")
  pwd_plot_df <- purrr::map_dfr(pwd_data, ~data.frame(distance = .x), .id = "replicate")
  
  # MODIFICATION: Re-level the replicate factor to ensure correct plotting order
  nnd_plot_df$replicate <- factor(nnd_plot_df$replicate, levels = sort(as.numeric(unique(nnd_plot_df$replicate))))
  pwd_plot_df$replicate <- factor(pwd_plot_df$replicate, levels = sort(as.numeric(unique(pwd_plot_df$replicate))))
  
  all_nnd_data_list[[group_name]] <- nnd_plot_df %>% mutate(treatment = group_name)
  all_pwd_data_list[[group_name]] <- pwd_plot_df %>% mutate(treatment = group_name)
  
  combined_nnd <- ggplot(nnd_plot_df, aes(x = distance, color = replicate)) +
    geom_density(linewidth = 1) +
    labs(title = paste(group_name, ": NND Replicates Overlaid"), x = "NND (BL)", y = "Density") +
    theme_minimal() + coord_cartesian(xlim = c(0, 20), ylim = c(0, 1.75))
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      panel.border = element_rect(color = "black", fill = NA))
  
  combined_pwd <- ggplot(pwd_plot_df, aes(x = distance, color = replicate)) +
    geom_density(linewidth = 1) +
    labs(title = paste(group_name, ": PWD Replicates Overlaid"), x = "PWD (BL)", y = "Density") +
    theme_minimal() + coord_cartesian(xlim = c(0, 20), ylim = c(0,1))
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      panel.border = element_rect(color = "black", fill = NA))
  
  # 3. Pooled Plots (with modifications)
  # NND Pooled
  all_nnd <- unlist(nnd_data)
  stats_nnd <- list(mean = mean(all_nnd), median = median(all_nnd), mode = calculate_mode(all_nnd))
  labels_nnd <- c(paste("Mean:", round(stats_nnd$mean, 2)), paste("Median:", round(stats_nnd$median, 2)), paste("Mode:", round(stats_nnd$mode, 2)))
  pooled_nnd <- ggplot(data.frame(distance = all_nnd), aes(x = distance)) +
    geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
    geom_density(color = "royalblue", linewidth = 1.2) +
    labs(title = paste(group_name, ": NND (pooled)"), x = "NND (BL)", y = "Density") +
    theme_minimal(base_size=14) + coord_cartesian(xlim = c(0, 20), ylim = c(0, 1.75)) +
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      plot.title=element_text(hjust=0.5, face="bold")) +
    geom_vline(aes(xintercept=stats_nnd$mean, color=labels_nnd[1], linetype=labels_nnd[1]), linewidth=1) +
    geom_vline(aes(xintercept=stats_nnd$median, color=labels_nnd[2], linetype=labels_nnd[2]), linewidth=1) +
    geom_vline(aes(xintercept=stats_nnd$mode, color=labels_nnd[3], linetype=labels_nnd[3]), linewidth=1) +
    scale_color_manual(name="Statistics", values=setNames(c("red", "black", "darkgreen"), labels_nnd)) +
    scale_linetype_manual(name="Statistics", values=setNames(c("solid", "dashed", "dotted"), labels_nnd))
  
  # PWD Pooled
  all_pwd <- unlist(pwd_data)
  stats_pwd <- list(mean = mean(all_pwd), median = median(all_pwd), mode = calculate_mode(all_pwd))
  labels_pwd <- c(paste("Mean:", round(stats_pwd$mean, 2)), paste("Median:", round(stats_pwd$median, 2)), paste("Mode:", round(stats_pwd$mode, 2)))
  pooled_pwd <- ggplot(data.frame(distance = all_pwd), aes(x = distance)) +
    geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
    geom_density(color = "royalblue", linewidth = 1.2) +
    labs(title = paste(group_name, ": PWD (pooled)"), x = "PWD (BL)", y = "Density") +
    theme_minimal(base_size=14) + coord_cartesian(xlim = c(0, 20), ylim = c(0,1)) +
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      plot.title=element_text(hjust=0.5, face="bold")) +
    geom_vline(aes(xintercept=stats_pwd$mean, color=labels_pwd[1], linetype=labels_pwd[1]), linewidth=1) +
    geom_vline(aes(xintercept=stats_pwd$median, color=labels_pwd[2], linetype=labels_pwd[2]), linewidth=1) +
    geom_vline(aes(xintercept=stats_pwd$mode, color=labels_pwd[3], linetype=labels_pwd[3]), linewidth=1) +
    scale_color_manual(name="Statistics", values=setNames(c("red", "black", "darkgreen"), labels_pwd)) +
    scale_linetype_manual(name="Statistics", values=setNames(c("solid", "dashed", "dotted"), labels_pwd))
  
  # --- Save all plots for the current treatment ---
  save_dir_nnd_group <- file.path(output_dir_nnd, gsub("\\+", "-", group_name))
  save_dir_pwd_group <- file.path(output_dir_pwd, gsub("\\+", "-", group_name))
  dir.create(save_dir_nnd_group, showWarnings = FALSE, recursive = TRUE)
  dir.create(save_dir_pwd_group, showWarnings = FALSE, recursive = TRUE)
  
  ggsave(file.path(save_dir_nnd_group, paste0(group_name, "_NND_replicates.jpeg")), final_nnd_layout, width = 12, height = 15)
  ggsave(file.path(save_dir_nnd_group, paste0(group_name, "_NND_combined.jpeg")), combined_nnd, width = 8, height = 6)
  ggsave(file.path(save_dir_nnd_group, paste0(group_name, "_NND_Pooled.jpeg")), pooled_nnd, width = 10, height = 7)
  
  ggsave(file.path(save_dir_pwd_group, paste0(group_name, "_PWD_replicates.jpeg")), final_pwd_layout, width = 12, height = 15)
  ggsave(file.path(save_dir_pwd_group, paste0(group_name, "_PWD_combined.jpeg")), combined_pwd, width = 8, height = 6)
  ggsave(file.path(save_dir_pwd_group, paste0(group_name, "_PWD_Pooled.jpeg")), pooled_pwd, width = 10, height = 7)
  
  cat(paste("--- Plots for", group_name, "saved successfully. ---\n\n"))
}

#==============================================================================
# STEP 4: GENERATE NEW GROUP-SIZE-4 COMPARATIVE PLOTS
#==============================================================================
cat("--- Generating final Group Size 4 comparative plots... ---\n")

# Combine all stored data into master dataframes
final_nnd_df <- bind_rows(all_nnd_data_list)
final_pwd_df <- bind_rows(all_pwd_data_list)

# --- NND Comparative Plot for G4 ---
if(nrow(final_nnd_df) > 0) {
  plot_nnd_g4 <- ggplot(final_nnd_df, aes(x = distance, color = treatment)) +
    geom_density(linewidth = 1.5) +
    scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
    labs(title = "Comparative NND Distributions for Group Size 4", x = "NND (BL)", y = "Density") +
    theme_minimal(base_size = 14) + coord_cartesian(xlim = c(0, 20), ylim = c(0, 1.75)) +
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      plot.title=element_text(hjust=0.5, face="bold"), panel.border=element_rect(color="black", fill=NA))
  
  ggsave(file.path(output_dir_nnd, "NND_Comparative_Pooled_Size_4.jpeg"), plot_nnd_g4, width = 11, height = 7)
  cat("--- Group Size 4 NND comparative plot saved. ---\n")
}

# --- PWD Comparative Plot for G4 ---
if(nrow(final_pwd_df) > 0) {
  plot_pwd_g4 <- ggplot(final_pwd_df, aes(x = distance, color = treatment)) +
    geom_density(linewidth = 1.5) +
    scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
    labs(title = "Comparative PWD Distributions for Group Size 4", x = "PWD (BL)", y = "Density") +
    theme_minimal(base_size = 14) + coord_cartesian(xlim = c(0, 20), ylim = c(0,1)) +
    theme(
      legend.position = c(1, 1),      # <-- Set position inside the plot
      legend.justification = c(1, 1), # <-- Anchor from its top-right corner
      plot.title=element_text(hjust=0.5, face="bold"), panel.border=element_rect(color="black", fill=NA))
  
  ggsave(file.path(output_dir_pwd, "PWD_Comparative_Pooled_Size_4.jpeg"), plot_pwd_g4, width = 11, height = 7)
  cat("--- Group Size 4 PWD comparative plot saved. ---\n")
}

cat("\n--- Analysis complete. ---\n")