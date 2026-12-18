
# ---------- Libraries ----------------------
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)
library(readxl)

# --- MODIFICATION 1: Define group name for easy changes ---
group_name <- "RB2" # Changed to the group of 2 name

replicate_numbers <- setdiff(1:21, c(17, 18, 19))

# ---------- Function to calculate Pairwise Distance (PWD) ---------------------
calculate_pwd <- function(data) {
  sqrt((data$fish1_x - data$fish2_x)^2 + (data$fish1_y - data$fish2_y)^2)
}

# ---------- Function to compute mode using density ----------------------------
calculate_mode <- function(x) {
  dens <- density(x, na.rm = TRUE) # Added na.rm = TRUE for robustness
  mode_index <- which.max(dens$y)
  dens$x[mode_index]
}

# ---------- Load Body Length (BL) data ----------------------------------------
bl_file <- "F:/Body_Size/only_F_Trails.xlsx"

# Read Body Length data
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))
print(bl_data)

# ---------- Input: Path to 2-fish position data files -------------------------
# --- FIX: Renamed this variable to 'directory' to match what is used below ---
directory <- sprintf("F:/New Preprocessed Data/Foraging/%s_F%d/positions/", group_name, replicate_numbers)
# --- FIX: The path variable was wrong (was folder_paths). Corrected to 'directory'. ---
# !!! ALSO: Please verify your pattern is correct. In other scripts, it was "trajectories_traj_positions.csv" !!!
file_names <- list.files(path = directory,
                         pattern = "trajectories_positions.csv",
                         full.names = TRUE)

# ---------- Initialize storage lists ------------------------------------------
pwd_data <- list()
pwd_plots <- list()

# ---------- Process each replicate --------------------------------------------
for (file in file_names) {
  # --- FIX: Correctly extract replicate number from file path (e.g., from ..._C13/...) ---
  replicate_id <- as.numeric(gsub(".*_F(\\d+).*", "\\1", file))
  
  if (is.na(replicate_id)) {
    warning(paste("Could not extract replicate number from file:", file, ". Skipping."))
    next # Skip to the next file
  }
  
  print(paste("Processing Replicate:", replicate_id))
  
  # --- FIX: Replaced entire block with the correct BL lookup logic ---
  # Create the identifier to match the "FILE NAME" column (e.g., "RB2_C1")
  file_identifier <- paste0(group_name, "_F", replicate_id)
  
  bl_value <- bl_data %>%
    filter(`FILE NAME` == file_identifier) %>%
    pull(`Group Mean`)
  
  if (length(bl_value) == 0 || is.na(bl_value) || length(bl_value) > 1) {
    warning(paste("Missing or duplicate BL value for", file_identifier, ". Skipping file:", file))
    next # Skip to the next file
  }
  # --- End of FIX for BL lookup ---
  
  print(paste("Body Length:", bl_value))
  
  # Read and clean data
  # --- FIX: Assuming input files are position data, not velocity data. ---
  # The column names fish1_x, fish1_y, etc., are needed.
  data <- read_csv(file, show_col_types = FALSE)
  data <- na.omit(data)
  
  # Calculate PWD normalized by BL
  pwd <- calculate_pwd(data) / bl_value
  
  # Store data
  pwd_data[[as.character(replicate_id)]] <- pwd # Store by character name for robustness
  
  # Create PWD histogram plot
  pwd_plot <- ggplot(data.frame(distance = pwd), aes(x = distance)) +
    geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "springgreen2", alpha = 0.7) + # Use after_stat(density) for modern ggplot2
    geom_density(color = "springgreen2",linewidth = 1) + # Use linewidth instead of size
    labs(title = paste(group_name, ": PWD - Replicate", replicate_id),
         x = "PWD (BL)",
         y = "Prob. Density") +
    theme_minimal() +
    coord_cartesian(ylim = c(0, 1), xlim = c(0, 28)) + # Use coord_cartesian to zoom without removing data
    scale_x_continuous(breaks = seq(0, 28, by = 2)) +
    theme(axis.title.x = element_text(margin = margin(t = 15)),
          axis.title.y = element_text(margin = margin(r = 15)),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
    )
  
  pwd_plots[[as.character(replicate_id)]] <- pwd_plot
}

# ---------- Create Layout for All Replicates ----------------------------------
if (length(pwd_plots) > 0) {
  final_pwd_layout <- wrap_plots(pwd_plots, ncol = 4)
}


# ---------- Combined Density Plot Across Replicates ---------------------------
replicate_colors <- c(
  "1" = "blue", "2" = "orange2", "3" = "chartreuse3", "4" = "brown3", "5" = "purple1",
  "6" = "darkgreen", "7" = "hotpink1", "8" = "gray40", "9" = "gold2", "10" = "cyan2",
  "11" = "red3", "12" = "darkorchid3", "13" = "olivedrab3", "14" = "deepskyblue3", "15" = "sienna3",
  "16" = "darkmagenta", "17" = "darkorange3", "18" = "seagreen3"#, "19" = "firebrick3", "20" = "dodgerblue3",
  # --- 6 New colors added below ---
  #"21" = "turquoise4"#, "22" = "maroon", "23" = "goldenrod", "24" = "darkslateblue",
  #"25" = "aquamarine3", "26" = "darkkhaki"
)

# Create a long-format dataframe for plotting
plot_df <- purrr::map_dfr(pwd_data, ~data.frame(distance = .x), .id = "replicate")

combined_pwd <- ggplot(plot_df, aes(x = distance, color = replicate)) +
  geom_density(linewidth = 1) +
  scale_color_manual(values = replicate_colors, guide = guide_legend(ncol = 2)) +
  labs(title = paste(group_name, ": PWD replicates overlaid"),
       x = "Pairwise Distance (BL)",
       y = "Prob. Density",
       color = "Replicates:") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 15), ylim = c(0, 1)) +
  scale_x_continuous(breaks = seq(0, 15, by = 2)) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.1)) +
  theme(
    legend.position = c(0.7, 0.7),
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.5),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )
print(combined_pwd)

# ---------- Pooled Data Plot with Mode and Median -----------------------------
# Calculate mode and median
all_pwd_values <- unlist(pwd_data)
mode_pwd <- calculate_mode(all_pwd_values)
median_pwd <- median(all_pwd_values, na.rm = TRUE)

# Create the plot
pooled_pwd <- ggplot(data.frame(distance = all_pwd_values), aes(x = distance)) +
  geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "springgreen2", alpha = 0.4) +
  geom_density(color = "springgreen2", linewidth = 1) +
  # --- FIX: Made title dynamic using the group_name variable ---
  labs(title = paste(group_name, ": PWD (pooled)"),
       x = "Pairwise Distance (BL)",
       y = "Prob. Density") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 13), ylim = c(0, 0.7)) + 
  scale_x_continuous(breaks = seq(0, 13, by = 1)) +
  scale_y_continuous(breaks = seq(0, 0.7, by = 0.1)) +
  
  # Add mode line and label
  geom_vline(xintercept = mode_pwd, color = "grey35", linetype = "dashed", linewidth = 1) +
  annotate("text", x = mode_pwd, y = 0.65,
           label = paste("Mode:", round(mode_pwd, 2)),
           color = "grey35", hjust = -0.1, size = 5) +
  
  # Add median line and label
  geom_vline(xintercept = median_pwd, color = "black", linetype = "dashed", linewidth = 1) +
  annotate("text", x = median_pwd, y = 0.6,
           label = paste("Median:", round(median_pwd, 2)),
           color = "black", hjust = -0.1, size = 5) +
  
  theme(  
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 13),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )
print(pooled_pwd)

# ---------- Save the Plots ----------------------------------------------------
# Create the directory if it doesn't exist to prevent errors
save_dir <- paste0("F:/Pairwise Distance/GS2/", group_name)
if (!dir.exists(save_dir)) {
  dir.create(save_dir, recursive = TRUE)
}

pwd_layout_path <- file.path(save_dir, paste0(group_name, "_PWD_replicates.jpeg"))
combined_pwd_path <- file.path(save_dir, paste0(group_name, "_PWD_combined.jpeg"))
pooled_pwd_path <- file.path(save_dir, paste0(group_name, "_PWD_Pooled.jpeg"))

# Use a condition to save only if plots were created
if (length(pwd_plots) > 0) {
  ggsave(pwd_layout_path, final_pwd_layout, width = 16, height = 12, dpi = 300)
  ggsave(combined_pwd_path, combined_pwd, width = 8, height = 6, dpi = 300)
  ggsave(pooled_pwd_path, pooled_pwd, width = 8, height = 6, dpi = 300)
  print(paste("Plots saved to:", save_dir))
} else {
  print("No data processed, so no plots were saved.")
}