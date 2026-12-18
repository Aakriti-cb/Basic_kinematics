
# Load necessary libraries
library(ggplot2)
library(readr)

# --- SETUP: Define which replicates are available ---
# Total of 16 replicates by taking numbers 1-18 and removing 6 and 12.
replicate_numbers <- 1:17
  #setdiff(1:22, c(13))


compute_polarization <- function(data) {
  required_cols <- c("fish1_vx", "fish2_vx", "fish3_vx", "fish4_vx",
                     "fish1_vy", "fish2_vy", "fish3_vy", "fish4_vy")
  
  if (!all(required_cols %in% colnames(data))) {
    stop("Missing velocity columns in the data.")
  }
  
  vx <- as.matrix(data[, c("fish1_vx", "fish2_vx", "fish3_vx", "fish4_vx")])
  vy <- as.matrix(data[, c("fish1_vy", "fish2_vy", "fish3_vy", "fish4_vy")])
  
  speeds <- sqrt(vx^2 + vy^2)
  # The function's internal NA handling is more precise than na.omit()
  valid_frames <- rowSums(is.na(speeds)) == 0
  
  # Return empty vector if no valid frames to avoid errors
  if (sum(valid_frames) == 0) return(numeric(0))
  
  vx <- vx[valid_frames, , drop = FALSE]
  vy <- vy[valid_frames, , drop = FALSE]
  speeds <- speeds[valid_frames, , drop = FALSE]
  
  unit_vx <- vx / speeds
  unit_vy <- vy / speeds
  
  sum_vx <- rowSums(unit_vx)
  sum_vy <- rowSums(unit_vy)
  
  polarization <- sqrt(sum_vx^2 + sum_vy^2) / 4
  
  return(polarization)
}

# Define input file paths using the specified replicate numbers
folder_paths <- sprintf("F:/New Preprocessed Data/Foraging/TL2+RB2_F%d/velocities/", replicate_numbers)

file_names <- list.files(path = folder_paths,
                         pattern = "trajectories_velocities.csv",
                         full.names = TRUE)

# Define output directory and create it if not exists
output_directory <- "F:/Polarization/Foraging/TL2+RB2/"
if (!dir.exists(output_directory)) {
  dir.create(output_directory, recursive = TRUE)
}

# Initialize an empty list to efficiently store data from each replicate
all_replicates_list <- list()

#--------------------------------------------------------------------------------
# REFACTORED: Process each file only ONCE in a single loop
for (file in file_names) {
  # FIX: Extract replicate ID from the FOLDER PATH, not the filename
  # FIX: Use the correct group name "TL1+RB3" and escape the "+"
  replicate_id <- as.numeric(gsub(".*TL2\\+RB2_F(\\d+).*", "\\1", file))
  
  # Check if ID extraction was successful
  if (is.na(replicate_id)) {
    warning(paste("Could not extract replicate ID from file path:", file))
    next # Skip to the next file
  }
  
  print(paste("Processing replicate:", replicate_id))
  
  data <- read_csv(file, show_col_types = FALSE)
  
  polarization_values <- compute_polarization(data)
  
  # Skip plotting if no valid data was found
  if (length(polarization_values) == 0) {
    print(paste("Skipping replicate", replicate_id, "due to no valid polarization data."))
    next
  }
  
  # Store data for combined plots later
  polarization_data <- data.frame(polarization = polarization_values, 
                                  Replicate = as.character(replicate_id))
  
  all_replicates_list[[replicate_id]] <- polarization_data
  
  # --- Generate and save individual plot for this replicate ---
  density_plot <- ggplot(polarization_data, aes(x = polarization)) +
    # FIX: Use `after_stat(density)` instead of outdated `..density..`
    geom_histogram(aes(y = after_stat(density)), bins = 150, fill = "slateblue", color = "slateblue", alpha = 0.4) +
    labs(
      # FIX: Use the correct group name in the title
      title = paste("Probability Density of Polarization (TL2+RB2: Replicate", replicate_id, ")"),
      x = "Polarization (0 to 1)",
      y = "Density"
    ) +
    # FIX: Combined xlim and scale_x_continuous for clarity
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) +
    
    scale_y_continuous(limits = c(0, 15), breaks = seq(0, 15, by = 3)) +
    theme_minimal()
  
  output_density_file <- paste0(output_directory, "TL2+RB2_polarization_rep", replicate_id, ".jpeg")
  ggsave(output_density_file, density_plot, width = 7, height = 5)
  
  print(paste("Saved plot for replicate", replicate_id))
}

# FIX: Efficiently combine the list of data frames into one
all_polarization_data <- do.call(rbind, all_replicates_list)

#--------------------------------------------------------------------------------
# Overlay all replicates in one plot (with ordered legend)

# Ensure replicates are ordered correctly in the legend using the specified numbers
all_polarization_data$Replicate <- factor(all_polarization_data$Replicate, levels = as.character(replicate_numbers))

# Define a color palette for the 16 available replicates
color_palette <- c(
  "blue", "orange2", "chartreuse2", "brown3", "purple1", "darkgreen", 
  "hotpink1", "darkgray", "gold2", "cyan2", "maroon", "olivedrab", 
  "sienna", "darkorchid", "red", "deepskyblue", "springgreen4", "magenta",
  "firebrick", "slateblue", "turquoise4"
  #, "yellowgreen", "deeppink3", 
  #"goldenrod", "slategray"
)

# Assign the colors to the specific replicate numbers
replicate_colors <- setNames(color_palette, as.character(replicate_numbers))


overlay_plot <- ggplot(all_polarization_data, aes(x = polarization, color = Replicate)) +
  geom_density(alpha = 0.9, na.rm = TRUE) +
  scale_color_manual(values = replicate_colors) +
  labs(
    title = "TL2+RB2: Polarization (Overlaid)",
    x = "Polarization (0 to 1)",
    y = "Density"
  ) +
  theme_minimal() +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) +
  scale_y_continuous(breaks = seq(0, 4, by = 0.5)) + # FIX: Wider breaks for readability
  guides(color = guide_legend(nrow = 2, title = "Replicate")) +
  theme(
    legend.position = "bottom",
    legend.background = element_rect(fill = "white", color = "black", linewidth = 0.5),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )

ggsave(paste0(output_directory, "TL2+RB2_polarization_overlaid.jpeg"), overlay_plot, width = 7, height = 5)

#--------------------------------------------------------------------------------
# Generate pooled density plot
# The `all_polarization_data` frame already contains the pooled data
pooled_plot <- ggplot(all_polarization_data, aes(x = polarization)) +
  geom_density(fill = "slateblue", alpha = 0.6, na.rm = TRUE) +
  labs(
    title = "TL2+RB2: Polarization (Pooled)",
    x = "Polarization (0 to 1)",
    y = "Density"
  ) +
  theme_minimal() +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1))

ggsave(paste0(output_directory, "TL2+RB2_polarization_pooled.jpeg"), pooled_plot, width = 7, height = 5)

print("All processing complete.")