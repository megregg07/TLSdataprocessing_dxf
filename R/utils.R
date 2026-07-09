#####################################################################
## UTILITY MODULE FOR DXF AUTO-CLEANING SPATIAL ARRAYS
#####################################################################

#' Streamlined text parser that extracts raw POINT coordinates safely
read_dxf_points <- function(filepath) {
  tryCatch({
    lines <- readLines(filepath, warn = FALSE)
    point_indices <- which(trimws(lines) == "POINT")
    
    if (length(point_indices) == 0) return(NULL)
    
    x_coords <- numeric(length(point_indices))
    y_coords <- numeric(length(point_indices))
    z_coords <- numeric(length(point_indices))
    
    for (i in seq_along(point_indices)) {
      start_idx = point_indices[i]
      end_idx <- min(start_idx + 15, length(lines))
      search_window <- trimws(lines[start_idx:end_idx])
      
      idx_10 <- which(search_window == "10")
      idx_20 <- which(search_window == "20")
      idx_30 <- which(search_window == "30")
      
      x_coords[i] <- as.numeric(search_window[idx_10[1] + 1])
      y_coords[i] <- as.numeric(search_window[idx_20[1] + 1])
      z_coords[i] <- as.numeric(search_window[idx_30[1] + 1])
    }
    
    points_df <- data.frame(X = x_coords, Y = y_coords, Z = z_coords)
    points_df <- na.omit(points_df)
    rownames(points_df) <- NULL
    
    return(points_df)
  }, error = function(e) {
    return(NULL)
  })
}

#' House-style tolerant nearest neighbor matcher calculating the absolute lowest error match
match_targets_with_scores <- function(set_a, set_b) {
  dist_a <- as.matrix(dist(set_a))
  dist_b <- as.matrix(dist(set_b))
  
  num_points_a <- nrow(set_a)
  num_points_b <- nrow(set_b)
  
  matches <- numeric(num_points_a)
  scores <- numeric(num_points_a)
  
  for (i in 1:num_points_a) {
    profile_a <- dist_a[i, -i] 
    
    diffs <- sapply(1:num_points_b, function(row_idx) {
      profile_b <- dist_b[row_idx, -row_idx]
      point_to_point_errors <- sapply(profile_a, function(dist_val) {
        min(abs(profile_b - dist_val))
      })
      return(mean(point_to_point_errors))
    })
    
    matches[i] <- which.min(diffs)
    scores[i]  <- min(diffs)
  }
  
  return(data.frame(match_idx = matches, score = scores))
}

#' Global Consensus Matrix Processing Engine
process_tls_data <- function(f1, f2, f3, f4, name_scheme = "Target", units = "Millimeters") {
  
  fixed_tolerance <- switch(units,
                            "Millimeters" = 50.0,     
                            "Meters"      = 0.050,    
                            "Feet"        = 0.160,    
                            "Inches"      = 2.000)    
  
  # 1. Identify file sizes and find the absolute cleanest (smallest) dataset size
  raw_datasets <- list(f1, f2, f3, f4)
  raw_counts   <- sapply(raw_datasets, nrow)
  target_goal  <- min(raw_counts)
  
  # 2. Dynamically pick the smallest file as our mathematical anchor template
  anchor_idx  <- which(raw_counts == target_goal)[1]
  anchor_file <- raw_datasets[[anchor_idx]]
  
  # 3. Match ALL four raw files against this clean anchor template
  m1 <- match_targets_with_scores(anchor_file, f1)
  m2 <- match_targets_with_scores(anchor_file, f2)
  m3 <- match_targets_with_scores(anchor_file, f3)
  m4 <- match_targets_with_scores(anchor_file, f4)
  
  # 4. Audit every row of the clean anchor
  valid_anchor_rows <- which(m1$score < fixed_tolerance & 
                               m2$score < fixed_tolerance & 
                               m3$score < fixed_tolerance & 
                               m4$score < fixed_tolerance)
  
  if (length(valid_anchor_rows) == 0) {
    stop("Data Processing Error: No common physical targets could be mathematically verified across your data files.")
  }
  
  # 5. Extract the perfectly aligned targets
  f1_final <- f1[m1$match_idx[valid_anchor_rows], ]
  f2_final <- f2[m2$match_idx[valid_anchor_rows], ]
  f3_final <- f3[m3$match_idx[valid_anchor_rows], ]
  f4_final <- f4[m4$match_idx[valid_anchor_rows], ]
  
  # 6. Construct the final output data frame layout
  TargetID <- paste0(name_scheme, sprintf("%02d", 1:nrow(f1_final)))
  
  cdat <- data.frame(
    TargetID, 
    cbind(f1_final, f2_final, f3_final, f4_final)
  )
  
  colnames(cdat)[2:ncol(cdat)] <- rep(c("X", "Y", "Z"), 4)
  rownames(cdat) <- NULL
  
  # -----------------------------------------------------------------
  # ARTIFACT REPORTING LAYER
  # -----------------------------------------------------------------
  # Check if any original files had more points than what survived in the clean data
  dropped_counts <- raw_counts - nrow(cdat)
  
  if (any(dropped_counts > 0)) {
    positions_with_artifacts <- which(dropped_counts > 0)
    msg_parts <- sapply(positions_with_artifacts, function(idx) {
      paste0("Position ", idx, " (removed ", dropped_counts[idx], " artifact", if(dropped_counts[idx] > 1) "s" else "", ")")
    })
    report_msg <- paste("Notice: Artifact(s) removed from", paste(msg_parts, collapse = ", "))
    
    # Attach the text message as a hidden attribute on the data frame
    attr(cdat, "artifact_msg") <- report_msg
  } else {
    attr(cdat, "artifact_msg") <- NULL
  }
  
  return(cdat)
}

#' Structural checks for missing files or completely broken imports
check_data_integrity <- function(datasets) {
  datasets = Filter(Negate(is.null), datasets)
  if (length(datasets) < 4) return("Error loading source data. Check DXF structural constraints.") 
  
  if (any(sapply(datasets, nrow) == 0)) {
    return("One or more uploaded DXF files do not contain any valid point vectors.")
  }
  
  if (any(sapply(datasets, function(df) any(is.na(df))))) {
    return("Incomplete or empty coordinates found inside the DXF point structures.")
  }
  
  if (any(sapply(datasets, ncol) != 3)) {
    return("Dimensional structural error: Point markers must contain 3 columns (X,Y,Z).")
  }
  
  return(NULL) 
}

#' Ensure all uploaded filenames are unique
check_unique_filenames <- function(files) {
  names <- sapply(files, function(f) f$name)
  names <- names[!sapply(names, is.null)]
  
  if (length(names) < 4) return(NULL) 
  if (length(unique(names)) < 4) {
    return("Error: All four uploaded DXF files must have completely unique filenames.")
  }
  return(NULL)
}