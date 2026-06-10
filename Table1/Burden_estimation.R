library(data.table)
library(stringr)

# =========================
# Paths
# =========================
input_dir <- "./input"
pop_dir   <- "./population"
out_dir   <- "./output"
sum_dir   <- "./summary"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(sum_dir, showWarnings = FALSE, recursive = TRUE)

# =========================
# Incidence / mortality rates (based on GBD)
# Values defined
# =========================
rate_list <- list(
  All_cause_Mortality = "GBD_RATE",
  CVD_Mortality = "GBD_RATE",
  RD_Mortality = "GBD_RATE",
  CVD_hospital_admissions = "GBD_RATE",
  RD_hospital_admissions = "GBD_RATE"
)

# =========================
# HR thresholds (based on our study)
# Values defined
# =========================
HR50_list <- list(
  All_cause_Mortality = "OUR_STUDY_HR50",
  All_cause_hospital_admissions = "OUR_STUDY_HR50",
  CVD_Mortality = "OUR_STUDY_HR50",
  RD_Mortality = "OUR_STUDY_HR50",
  CVD_hospital_admissions = "OUR_STUDY_HR50",
  RD_hospital_admissions = "OUR_STUDY_HR50"
)

HR75_list <- list(
  All_cause_Mortality = "OUR_STUDY_HR75",
  All_cause_hospital_admissions = "OUR_STUDY_HR75",
  CVD_Mortality = "OUR_STUDY_HR75",
  RD_Mortality = "OUR_STUDY_HR75",
  CVD_hospital_admissions = "OUR_STUDY_HR75",
  RD_hospital_admissions = "OUR_STUDY_HR75"
)

# =========================
# Files
# =========================
files <- list.files(input_dir, "_AQHI\\.csv$", full.names = TRUE)

all_sum <- list()

for (f in files) {
  
  pop_file <- file.path(pop_dir, "population.csv")
  pop <- fread(pop_file)[, .(OBJECTID, Pop)]
  
  dt <- fread(f)
  setnames(dt, gsub("-", "_", names(dt)))
  
  df <- merge(dt, pop, by = "OBJECTID", all.x = TRUE)
  
  for (d in names(rate_list)) {
    
    hr <- paste0("HR_", d)
    if (!hr %in% names(df)) next
    
    r   <- rate_list[[d]]
    h50 <- HR50_list[[d]]
    h75 <- HR75_list[[d]]
    
    # baseline burden
    df[, paste0("DeltaM_", d) :=
         pmax(0, get(hr) - 1) * (Pop / 100000) * r]
    
    # HR50 scenario
    df[, paste0("DeltaM_50_", d) :=
         pmax(0, get(hr) - h50) * (Pop / 100000) * r]
    
    # HR75 scenario
    df[, paste0("DeltaM_75_", d) :=
         pmax(0, get(hr) - h75) * (Pop / 100000) * r]
  }
  
  delta_cols <- grep("^DeltaM_", names(df), value = TRUE)
  df_out <- df[, c("OBJECTID", "Pop", delta_cols), with = FALSE]
  
  df_out[, (delta_cols) := lapply(.SD, round, 6), .SDcols = delta_cols]
  
  # =========================
  # Output (standardized naming)
  # =========================
  fwrite(df_out,
         file.path(out_dir,
                   paste0("DeltaM_output_", basename(f))))
  
  # =========================
  # Daily aggregation
  # =========================
  sum_dt <- data.table(t(colSums(df_out[, ..delta_cols], na.rm = TRUE)))
  
  sum_dt[, Date := str_extract(basename(f), "^\\d{4}-\\d{2}-\\d{2}")]
  
  fwrite(sum_dt,
         file.path(sum_dir,
                   paste0("DeltaM_sum_", sum_dt$Date, ".csv")))
  
  all_sum[[sum_dt$Date]] <- sum_dt
}

# =========================
# Final aggregation
# =========================
big_sum <- rbindlist(all_sum, fill = TRUE)

big_sum[, (setdiff(names(big_sum), "Date")) :=
          lapply(.SD, round, 6),
        .SDcols = setdiff(names(big_sum), "Date")]

fwrite(big_sum,
       file.path(sum_dir, "DeltaM_sum_all.csv"))