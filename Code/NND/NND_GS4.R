# Outputs are Histogram plots for NND and PWD: layout of replicates, overalaid contours, pooled plot  
# histograms would not account for individual fish but the replicate itself
# Required Libraries
library(ggplot2)
library(dplyr)
library(readr)
library(patchwork)
library(readxl)  # Load the readxl package
# --- FIX: Corrected typo in library call ---
library(patchwork)

# Function to calculate near-neighbor distance (NND) and pairwise distances (PWD)
calculate_distances <- function(data) {
  distances <- data.frame(
    d1 = sqrt((data$fish1_x - data$fish2_x)^2 + (data$fish1_y - data$fish2_y)^2),
    d2 = sqrt((data$fish1_x - data$fish3_x)^2 + (data$fish1_y - data$fish3_y)^2),
    d3 = sqrt((data$fish1_x - data$fish4_x)^2 + (data$fish1_y - data$fish4_y)^2),
    d4 = sqrt((data$fish2_x - data$fish3_x)^2 + (data$fish2_y - data$fish3_y)^2),
    d5 = sqrt((data$fish2_x - data$fish4_x)^2 + (data$fish2_y - data$fish4_y)^2),
    d6 = sqrt((data$fish3_x - data$fish4_x)^2 + (data$fish3_y - data$fish4_y)^2)
  )
  # Calculate NND (minimum distance per frame)
  nnd <- apply(distances, 1, min, na.rm = TRUE)
  # Calculate PWD (all pairwise distances in one vector)
  pwd <- as.vector(as.matrix(distances))
  return(list(nnd = nnd, pwd = pwd))
}

# Function to calculate mode
calculate_mode <- function(x) {
  dens <- density(x, na.rm = TRUE)
  mode_index <- which.max(dens$y)
  mode_value <- dens$x[mode_index]
  return(mode_value)
}

# --- MODIFICATION 1: Define group name for easy changes ---
group_name <- "TL4" # Changed to the group of 4 name

# !!! IMPORTANT: Update the replicate numbers for your new RB4 group !!!
replicate_numbers <- 1:17 #setdiff(1:22, c(13)) 

# ---------- Load Body Length (BL) data ----------------------------------------
bl_file <- "F:/Body_Size/only_F_Trails.xlsx"

# Read Body Length data
bl_data <- read_excel(bl_file) %>%
  select(`FILE NAME`, `Group Mean`) %>%
  mutate(`FILE NAME` = trimws(`FILE NAME`))
print(bl_data)

# ---------- Input: Path to 4-fish position data files -------------------------
directory <- sprintf("F:/New Preprocessed Data/Foraging/%s_F%d/positions/", group_name, replicate_numbers)
file_names <- list.files(path = directory,
                         pattern = "trajectories_positions.csv",
                         full.names = TRUE)

# Initialize lists to store NND, PWD plots, and data
nnd_plots <- list()
pwd_plots <- list()
nnd_data <- list()
pwd_data <- list()

# Loop through each file to process and generate plots -------------------------
for (file in file_names) {
  # --- FIX: Correctly extract replicate number from file path (e.g., from ..._C13/...) ---
  replicate_id <- as.numeric(gsub(".*_F(\\d+).*", "\\1", file))
  
  if (is.na(replicate_id)) {
    warning(paste("Could not extract replicate ID from file:", file))
    next
  }
  
  print(paste("Processing replicate no.", replicate_id))
  
  # --- FIX: Replaced entire block with correct BL lookup logic ---
  file_identifier <- paste0(group_name, "_F", replicate_id)
  
  bl_value <- bl_data %>% 
    filter(`FILE NAME` == file_identifier) %>% 
    pull(`Group Mean`)
  
  if (length(bl_value) == 0 || is.na(bl_value) || length(bl_value) > 1) {
    warning(paste("Missing or duplicate BL value for", file_identifier, ". Skipping file."))
    next
  }
  # --- End of FIX ---
  
  print(paste("Body Length = ", bl_value))
  
  # Load the dataset and remove NaN values
  data <- read_csv(file, show_col_types = FALSE)
  data <- na.omit(data)  # Remove rows with NaN values
  
  # Calculate NND and PWD
  distances <- calculate_distances(data)
  nnd <- distances$nnd / bl_value  # Normalize NND by BL
  pwd <- distances$pwd / bl_value  # Normalize PWD by BL
  
  # Store normalized data for pooling later
  nnd_data[[as.character(replicate_id)]] <- nnd
  pwd_data[[as.character(replicate_id)]] <- pwd
  
  # histogram plot for NND
  nnd_plot <- ggplot(data.frame(distance = nnd), aes(x = distance)) +
    # --- FIX: Updated to modern ggplot syntax ---
    geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
    geom_density(color = "royalblue", linewidth = 1) + # Use linewidth
    # --- FIX: Made title dynamic ---
    labs(title = paste(group_name, "NND: Replicate", replicate_id),
         x = "Near-Neighbor Distance (BL)",
         y = "Probability Density") +
    theme_minimal() +
    coord_cartesian(ylim = c(0, 2), xlim = c(0, 4.5)) + # --- Y-AXIS LIMIT CHANGED ---
    scale_x_continuous(breaks = seq(0, 10, by = 0.5)) +
    theme(axis.title.x = element_text(margin = margin(t = 15)),
          axis.title.y = element_text(margin = margin(r = 15)))
  
  # histogram plot for PWD
  pwd_plot <- ggplot(data.frame(distance = pwd), aes(x = distance)) +
    # --- FIX: Updated to modern ggplot syntax ---
    geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
    geom_density(color = "royalblue", linewidth = 1) + # Use linewidth
    # --- FIX: Made title dynamic ---
    labs(title = paste(group_name, "PWD: Replicate", replicate_id),
         x = "Pairwise Distance (BL)",
         y = "Probability Density") +
    theme_minimal() +
    coord_cartesian(ylim = c(0, 1), xlim = c(0, 10)) + # --- Y-AXIS LIMIT CHANGED ---
    scale_x_continuous(breaks = seq(0, 10, by = 1)) +
    theme(axis.title.x = element_text(margin = margin(t = 15)),
          axis.title.y = element_text(margin = margin(r = 15)))
  
  # Store the plots in the respective lists
  nnd_plots[[as.character(replicate_id)]] <- nnd_plot
  pwd_plots[[as.character(replicate_id)]] <- pwd_plot
}

# Arrange all NND plots in a grid
if (length(nnd_plots) > 0) {
  final_nnd_layout <- wrap_plots(nnd_plots, ncol = 3)
}
if (length(pwd_plots) > 0) {
  final_pwd_layout_pwd <- wrap_plots(pwd_plots, ncol = 3)
}


#---------- Create combined contour plots for NND and PWD ----------------------
replicate_colors <- c(
  "1" = "blue", "2" = "orange2", "3" = "chartreuse2",  
  "4" = "brown3", "5" = "purple1", "6" = "darkgreen",  
  "7" = "hotpink1", "8" = "darkgray", "9" = "gold2", "10" = "cyan2",
  "11" = "red3", "12" = "darkorchid3",
  "13" = "olivedrab3", "14" = "deepskyblue3", "15" = "sienna3",
  # --- 11 New colors added below ---
  "16" = "darkmagenta", "17" = "yellowgreen", "18" = "deeppink3",
  "19" = "goldenrod", "20" = "slategray"#, "21" = "turquoise4",
  #"22" = "maroon", "23" = "aquamarine3", "24" = "firebrick",
  #"25" = "darkslateblue", "26" = "darkkhaki"
)

# --- FIX: Created a robust dataframe for plotting that handles missing replicates ---
nnd_plot_df <- purrr::map_dfr(nnd_data, ~data.frame(distance = .x), .id = "replicate")
pwd_plot_df <- purrr::map_dfr(pwd_data, ~data.frame(distance = .x), .id = "replicate")

#NND
combined_nnd <- ggplot(nnd_plot_df, aes(x = distance, color = replicate)) +
  geom_density(linewidth = 1) +
  scale_color_manual(values = replicate_colors) +  
  # --- FIX: Made title dynamic ---
  labs(title = paste(group_name, ": NND Contours overlaid"), x = "Near-Neighbor Distance (BL)", y = "Density", color = "Replicates :") +
  theme_minimal()+
  coord_cartesian(ylim = c(0, 2), xlim = c(0, 4.5)) + # --- Y-AXIS LIMIT CHANGED ---
  scale_x_continuous(breaks = seq(0, 10, by = 0.5)) +
  theme(
    legend.position = "right",  
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.5)  
  )

#PWD
combined_pwd <- ggplot(pwd_plot_df, aes(x = distance, color = replicate)) +
  geom_density(linewidth = 1) +
  scale_color_manual(values = replicate_colors) +  
  # --- FIX: Made title dynamic ---
  labs(title = paste(group_name, ": PWD Contours overlaid"), x = "Pairwise Distance (BL)", y = "Probability Density", color = "Replicates :") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 1), xlim = c(0, 10)) + # --- Y-AXIS LIMIT CHANGED ---
  scale_x_continuous(breaks = seq(0, 10, by = 1)) +
  theme(
    legend.position = "right",  
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.5)  
  )

# -----------Create pooled data plots for NND and PWD --------------------------
# Calculate modes for NND and PWD
mode_nnd <- calculate_mode(unlist(nnd_data))
mode_pwd <- calculate_mode(unlist(pwd_data))

#NND
pooled_nnd <- ggplot(data.frame(distance = unlist(nnd_data)), aes(x = distance)) +
  geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
  geom_density(color = "royalblue", linewidth = 1) +
  # --- FIX: Made title dynamic ---
  labs(title = paste(group_name, ": NND pooled data"), x = "Near-Neighbor Distance (BL)", y = "Probability Density" , color = "Replicates :") +
  theme_minimal()+
  coord_cartesian(ylim = c(0, 2), xlim = c(0, 4.5)) + # --- Y-AXIS LIMIT CHANGED ---
  scale_x_continuous(breaks = seq(0, 10, by = 0.5)) +
  geom_vline(xintercept = mode_nnd, color = "black", linetype = "dashed", linewidth = 1) +
  annotate("text", x = mode_nnd, y = 1.0, label = paste("Mode:", round(mode_nnd, 2)),  
           color = "black", hjust = -0.1, size = 5)

#PWD
pooled_pwd <- ggplot(data.frame(distance = unlist(pwd_data)), aes(x = distance)) +
  geom_histogram(aes(y = after_stat(density)), bins = 70, fill = "royalblue", alpha = 0.7) +
  geom_density(color = "royalblue", linewidth = 1) +
  # --- FIX: Made title dynamic ---
  labs(title = paste(group_name, ": PWD pooled data"), x = "Pairwise Distance (BL)", y = "Probability Density") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 1), xlim = c(0, 10)) + # --- Y-AXIS LIMIT CHANGED ---
  scale_x_continuous(breaks = seq(0, 10, by = 1)) +
  geom_vline(xintercept = mode_pwd, color = "black", linetype = "dashed", linewidth = 1) +
  annotate("text", x = mode_pwd, y = 0.65, label = paste("Mode:", round(mode_pwd, 2)),  
           color = "black", hjust = -0.1, size = 5)

# --------------- Save the plots as JPEGs --------------------------------------
# --- FIX: Made save directory dynamic and unique for NND/PWD ---
save_dir_nnd <- file.path("F:/NND/Foraging", group_name)
save_dir_pwd <- file.path("F:/PWD/Foraging", group_name)
dir.create(save_dir_nnd, showWarnings = FALSE, recursive = TRUE)
dir.create(save_dir_pwd, showWarnings = FALSE, recursive = TRUE)

# --- FIX: Created unique variable names for each file path ---
nnd_layout_path <- file.path(save_dir_nnd, paste0(group_name, "_NND_replicates.jpeg"))
pwd_layout_path <- file.path(save_dir_pwd, paste0(group_name, "_PWD_replicates.jpeg"))
combined_nnd_path <- file.path(save_dir_nnd, paste0(group_name, "_NND_combined.jpeg"))
combined_pwd_path <- file.path(save_dir_pwd, paste0(group_name, "_PWD_combined.jpeg"))
pooled_nnd_path <- file.path(save_dir_nnd, paste0(group_name, "_NND_Pooled.jpeg"))
pooled_pwd_path <- file.path(save_dir_pwd, paste0(group_name, "_PWD_Pooled.jpeg"))

# --- FIX: Saving correct objects to correct paths ---
if (length(nnd_plots) > 0) {
  ggsave(nnd_layout_path, final_nnd_layout, width = 12, height = 15)
  ggsave(combined_nnd_path, combined_nnd, width = 8, height = 6)
  ggsave(pooled_nnd_path, pooled_nnd, width = 8, height = 6)
  print(paste("NND plots saved to:", save_dir_nnd))
}

if (length(pwd_plots) > 0) {
  ggsave(pwd_layout_path, final_pwd_layout_pwd, width = 12, height = 15)
  ggsave(combined_pwd_path, combined_pwd, width = 8, height = 6)
  ggsave(pooled_pwd_path, pooled_pwd, width = 8, height = 6)
  print(paste("PWD plots saved to:", save_dir_pwd))
}