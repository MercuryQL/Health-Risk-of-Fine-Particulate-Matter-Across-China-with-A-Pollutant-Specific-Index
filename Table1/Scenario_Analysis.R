library(data.table)
library(stringr)

# =========================
# Paths (generic / upload-ready)
# =========================
input_dir  <- "./input"
pop_file   <- "./population"
output_dir <- "./output"
sum_dir    <- "./summary"

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(sum_dir, showWarnings = FALSE, recursive = TRUE)

# =========================
# Population data
# =========================
pop_dt <- fread(pop_file)

# =========================
# Incidence / mortality rates (based on GBD)
# =========================
rate_list <- list(
  "All-cause Mortality"      = "GBD_RATE",
  "CVD Mortality"           = "GBD_RATE",
  "RD Mortality"            = "GBD_RATE",
  "CVD hospital admissions" = "GBD_RATE",
  "RD hospital admissions"  = "GBD_RATE"
)

# =========================
# Files (generic pattern)
# =========================
files <- list.files(input_dir,
                    pattern = "_Adjusted_PM_HR\\.csv$",
                    full.names = TRUE)

all_sum_list <- list()

for (f in files) {
  
  message("Processing: ", basename(f))
  
  pm_dt <- fread(f)
  df <- merge(pm_dt, pop_dt, by = "OBJECTID", all.x = TRUE)
  
  for (d in names(rate_list)) {
    
    I <- rate_list[[d]]
    
    df[, paste0("DeltaM_Low_", d) :=
         (get(paste0("PredictPM_HR_", d)) -
            get(paste0("PM_AQHI_Low_", d))) * (Pop / 100000) * I]
    
    df[, paste0("DeltaM_Medium_", d) :=
         (get(paste0("PredictPM_HR_", d)) -
            get(paste0("PM_AQHI_Medium_", d))) * (Pop / 100000) * I]
    
    df[, paste0("DeltaM_Down1_", d) :=
         (get(paste0("PredictPM_HR_", d)) -
            get(paste0("PM_AQHI_Down1_", d))) * (Pop / 100000) * I]
    
    df[, paste0("DeltaM_HR_minus1_", d) :=
         (get(paste0("PredictPM_HR_", d)) - "OUR_STUDY_HR_BASELINE") *
         (Pop / 100000) * I]
  }
  
  # keep columns
  delta_cols <- grep("^DeltaM_", names(df), value = TRUE)
  df_final <- df[, c("OBJECTID", "Pop", delta_cols), with = FALSE]
  
  df_final[, (delta_cols) := lapply(.SD, round, 6), .SDcols = delta_cols]
  
  # =========================
  # Output file (standardized name)
  # =========================
  fwrite(df_final,
         file.path(output_dir,
                   paste0("DeltaM_output_", basename(f))))
  
  # =========================
  # Daily aggregation
  # =========================
  sum_dt <- data.table(t(colSums(df_final[, ..delta_cols], na.rm = TRUE)))
  
  date_tag <- str_extract(basename(f), "^\\d{4}-\\d{2}-\\d{2}")
  sum_dt[, Date := date_tag]
  
  fwrite(sum_dt,
         file.path(sum_dir,
                   paste0("DeltaM_sum_", date_tag, ".csv")))
  
  all_sum_list[[date_tag]] <- sum_dt
}

# =========================
# Final aggregation
# =========================
big_sum <- rbindlist(all_sum_list, fill = TRUE)

big_sum[, (setdiff(names(big_sum), "Date")) :=
          lapply(.SD, round, 2),
        .SDcols = setdiff(names(big_sum), "Date")]

fwrite(big_sum,
       file.path(sum_dir, "DeltaM_sum_all.csv"))