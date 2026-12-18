
# Loading Libraries, Defining the Groups and Folder path

# Load necessary libraries
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)
library(readxl)
library(stringr)


# Master list of all treatment groups
treatment_groups <- c(
  "RB2", "TL2", "TL1+RB1", # Group Size 2
  "RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1" # Group Size 4
)

# Defining the group size (number of fish) for each treatment group
get_group_size <- function(group_name) {
  case_when(
    group_name %in% c("RB2", "TL2", "TL1+RB1") ~ 2,
    group_name %in% c("RB4", "TL4", "TL1+RB3", "TL2+RB2", "TL3+RB1") ~ 4,
    TRUE ~ NA_integer_
  )
}

# Base folder paths
base_folder <- "F:/New Preprocessed Data/Foraging/"
bl_file <- "F:/Body_Size/only_F_Trails.xlsx"
output_directory <- "F:/Pairwise Distance/"

# Defining a color scheme for the comparative plots
treatment_colors <- c(
  "RB1" = "#1f77b4", "RB2" = "#ff6B6B", "RB4" = "#E41A1C",
  "TL1" = "#d62728", "TL2" = "#4ECDC4", "TL4" = "#377AB8",
  "TL1+RB1" = "#C792EA", "TL1+RB3" = "#4DAF4A",
  "TL2+RB2" = "#984EA3", "TL3+RB1" = "#FF7F00"
)



# FUNCTIONS & DATA LOADING

# Function to calculate PWD for 4 fish (6 pairs)
calculate_pwd_4fish <- function(data) {
  pwd_12 <- sqrt((data$fish1_x - data$fish2_x)^2 + (data$fish1_y - data$fish2_y)^2)
  pwd_13 <- sqrt((data$fish1_x - data$fish3_x)^2 + (data$fish1_y - data$fish3_y)^2)
  pwd_14 <- sqrt((data$fish1_x - data$fish4_x)^2 + (data$fish1_y - data$fish4_y)^2)
  pwd_23 <- sqrt((data$fish2_x - data$fish3_x)^2 + (data$fish2_y - data$fish3_y)^2)
  pwd_24 <- sqrt((data$fish2_x - data$fish4_x)^2 + (data$fish2_y - data$fish4_y)^2)
  pwd_34 <- sqrt((data$fish3_x - data$fish4_x)^2 + (data$fish3_y - data$fish4_y)^2)
  return(c(pwd_12, pwd_13, pwd_14, pwd_23, pwd_24, pwd_34))
}

# Function to calculate PWD for 2 fish (1 pair)
calculate_pwd_2fish <- function(data) {
  sqrt((data$fish1_x - data$fish2_x)^2 + (data$fish1_y - data$fish2_y)^2)
}

# Function to compute mode
calculate_mode <- function(x) {
  dens <- density(x, na.rm = TRUE)
  dens$x[which.max(dens$y)]
}

# Load Body Length data once
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))

cat("--- Body length data loaded successfully. ---\n\n")

# Initialize a list to store data for the final comparative plot
all_treatments_data <- list()


# PROCESS EACH TREATMENT GROUP INDIVIDUALLY

for (group_name in treatment_groups) {
  
  cat(paste("--- Processing Treatment:", group_name, "---\n"))
  group_size <- get_group_size(group_name)
  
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
  
  # Initialize storage lists FOR THIS GROUP
  pwd_data <- list()
  pwd_plots <- list()
  
  # Process each replicate file for the current group
  for (file in file_names) {
    replicate_id <- as.numeric(gsub(".*_F(\\d+).*", "\\1", file))
    if (is.na(replicate_id)) next
    
    file_identifier <- paste0(group_name, "_F", replicate_id)
    bl_value <- bl_data %>%
      filter(`FILE NAME` == file_identifier) %>%
      pull(`Group Mean`)
    
    if (length(bl_value) == 0 || is.na(bl_value)) next
    
    data <- read_csv(file, show_col_types = FALSE) %>% na.omit()
    
    pwd <- if (group_size == 4) {
      calculate_pwd_4fish(data) / bl_value
    } else {
      calculate_pwd_2fish(data) / bl_value
    }
    
    pwd_data[[as.character(replicate_id)]] <- pwd
    
    # Create individual replicate histogram plot
    pwd_plot <- ggplot(data.frame(distance = pwd), aes(x = distance)) +
      geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "springgreen2", alpha = 0.7) +
      geom_density(color = "springgreen2", linewidth = 1) +
      labs(title = paste(group_name, ": PWD - Replicate", replicate_id), x = "PWD (BL)", y = "Prob. Density") +
      theme_minimal() + 
      coord_cartesian(ylim = c(0, 1), xlim = c(0, 30)) + 
      scale_x_continuous(breaks = seq(0, 30, by = 5)) +
      scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
      theme(
        legend.position = c(1, 1),      
        legend.justification = c(1, 1), 
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
        )
    
    pwd_plots[[as.character(replicate_id)]] <- pwd_plot
  }
  
  if (length(pwd_data) == 0) {
    cat(paste("No valid data processed for", group_name, ". Skipping plot generation.\n\n"))
    next
  }
  
  # Create and save the 3 original plots for the current treatment
  
  # 1. Replicate Grid Plot
  final_pwd_layout <- wrap_plots(pwd_plots, ncol = 4)
  
  # 2. Overlaid Replicates Plot
  plot_df <- purrr::map_dfr(pwd_data, ~data.frame(distance = .x), .id = "replicate")
  # Store this data for the final comparative plot
  all_treatments_data[[group_name]] <- plot_df %>% mutate(treatment = group_name)
  
  combined_pwd <- ggplot(plot_df, aes(x = distance, color = replicate)) +
    geom_density(linewidth = 1) +
    labs(title = paste(group_name, ": PWD replicates overlaid"), x = "Pairwise Distance (BL)", y = "Prob. Density") +
    theme_minimal() + 
    coord_cartesian(xlim = c(0, 30), ylim = c(0, 1)) + 
    theme(
      legend.position = c(1, 1),      
      legend.justification = c(1, 1), 
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
  
  # 3. Pooled Plot 
  all_pwd_values <- unlist(pwd_data)
  mode_pwd <- calculate_mode(all_pwd_values)
  median_pwd <- median(all_pwd_values, na.rm = TRUE)
  mean_pwd <- mean(all_pwd_values, na.rm = TRUE)
  
  # Labels for the legend
  mean_label <- paste("Mean:", round(mean_pwd, 2))
  median_label <- paste("Median:", round(median_pwd, 2))
  mode_label <- paste("Mode:", round(mode_pwd, 2))
  
  pooled_pwd <- ggplot(data.frame(distance = all_pwd_values), aes(x = distance)) +
    geom_histogram(aes(y = after_stat(density)), bins = 100, fill = "royalblue", alpha = 0.5) +
    geom_density(color = "royalblue", linewidth = 1.2) +
    labs(title = paste(group_name, ": PWD (pooled)"), x = "Pairwise Distance (BL)", y = "Prob. Density") +
    theme_minimal(base_size = 14) +
    coord_cartesian(xlim = c(0, 30), ylim = c(0,1)) + 
    scale_x_continuous(breaks = seq(0, 30, by = 5)) +
    scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
    theme(
      panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = c(1, 1),      
      legend.justification = c(1, 1), 
    ) +
    # Legend
    geom_vline(aes(xintercept = mean_pwd, color = mean_label, linetype = mean_label), linewidth = 1) +
    geom_vline(aes(xintercept = median_pwd, color = median_label, linetype = median_label), linewidth = 1) +
    geom_vline(aes(xintercept = mode_pwd, color = mode_label, linetype = mode_label), linewidth = 1) +
    scale_color_manual(name = "Statistics", values = setNames(c("red", "black", "darkgreen"), c(mean_label, median_label, mode_label))) +
    scale_linetype_manual(name = "Statistics", values = setNames(c("solid", "dashed", "dotted"), c(mean_label, median_label, mode_label)))
  
  # Save the plots for the current treatment 
  save_dir <- file.path(output_directory, gsub("\\+", "-", group_name))
  if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)
  
  ggsave(file.path(save_dir, paste0(group_name, "_PWD_replicates.jpeg")), final_pwd_layout, width = 16, height = 12, dpi = 300)
  ggsave(file.path(save_dir, paste0(group_name, "_PWD_combined.jpeg")), combined_pwd, width = 8, height = 6, dpi = 300)
  ggsave(file.path(save_dir, paste0(group_name, "_PWD_Pooled.jpeg")), pooled_pwd, width = 10, height = 7, dpi = 300)
  
  cat(paste("Plots for", group_name, "saved to:", save_dir, "\n\n"))
}


# GENERATING GROUP-SIZE-WISE COMPARATIVE PLOTS

cat("Generating final comparative plots by group size...\n")

# Combine all stored data into one master dataframe
final_plot_data <- bind_rows(all_treatments_data) %>%
  mutate(group_size = get_group_size(treatment))

# Plot for Group Size 2
data_gs2 <- final_plot_data %>% filter(group_size == 2)
if(nrow(data_gs2) > 0) {
  plot_gs2 <- ggplot(data_gs2, aes(x = distance, color = treatment)) +
    geom_density(linewidth = 1.5) +
    scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
    labs(title = "Comparative PWD Distributions for Group Size 2", x = "Pairwise Distance (BL)", y = "Probability Density") +
    theme_minimal(base_size = 14) +
    coord_cartesian(xlim = c(0, 30), ylim = c(0,1)) + 
    scale_x_continuous(breaks = seq(0, 30, by = 5)) +
    scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
    theme(
      legend.position = c(1, 1),      
      legend.justification = c(1, 1), 
      plot.title = element_text(hjust = 0.5, face = "bold"), panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
  
  ggsave(file.path(output_directory, "PWD_Comparative_Pooled_Size_2.jpeg"), plot_gs2, width = 11, height = 7, dpi = 300)
  cat("Group Size 2 comparative plot saved.\n")
}

# Plot for Group Size 4
data_gs4 <- final_plot_data %>% filter(group_size == 4)
if(nrow(data_gs4) > 0) {
  plot_gs4 <- ggplot(data_gs4, aes(x = distance, color = treatment)) +
    geom_density(linewidth = 1.5) +
    scale_color_manual(values = treatment_colors, name = "Treatment Group:") +
    labs(title = "Comparative PWD Distributions for Group Size 4", x = "Pairwise Distance (BL)", y = "Probability Density") +
    theme_minimal(base_size = 14) +
    coord_cartesian(xlim = c(0, 30), ylim = c(0,1)) + 
    scale_x_continuous(breaks = seq(0, 30, by = 5)) +
    scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
    theme(
      legend.position = c(1, 1),      
      legend.justification = c(1, 1), 
      plot.title = element_text(hjust = 0.5, face = "bold"), panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
      )
  
  ggsave(file.path(output_directory, "PWD_Comparative_Pooled_Size_4.jpeg"), plot_gs4, width = 11, height = 7, dpi = 300)
  cat(" Group Size 4 comparative plot saved.\n")
}

cat("\n Analysis complete.\n")