library(data.table)
library(dplyr)
library(stringr)
library(ggplot2)

# =========================
# Input data
# =========================
data <- fread("./data/input.csv")

# =========================
# City groups (pre-standardized)
# =========================
data[, CityGroup_en := factor(CityGroup_en,
                              levels = c("China", "BTH", "YRD", "PRD", "CYC")
)]

# =========================
# Remove one outcome category
# =========================
data <- data[!str_detect(Indicator, "All-cause hospital admissions")]

# =========================
# Outcome + CI definition
# =========================
data <- data %>%
  mutate(
    CI = case_when(
      str_detect(Indicator, "_LCI_") ~ "LCI",
      str_detect(Indicator, "_UCI_") ~ "UCI",
      TRUE ~ "Main"
    ),
    Outcome = Indicator %>%
      str_remove("_LCI") %>%
      str_remove("_UCI") %>%
      str_remove("Count_AQHI_") %>%
      str_remove("_Greater_Equal_4")
  )

# =========================
# Colors
# =========================
cols <- c("#fd968f","#f7d323","#40c2a8","#73dbda","#0e4577")
names(cols) <- levels(data$CityGroup_en)

# =========================
# Output
# =========================
out_dir <- "./figures"
dir.create(out_dir, showWarnings = FALSE)

# =========================
# Plot loop
# =========================
for (o in unique(data$Outcome)) {
  
  df <- data[Outcome == o]
  
  p <- ggplot(df, aes(Year, Proportion * 100,
                      color = CityGroup_en,
                      fill = CityGroup_en,
                      group = CityGroup_en)) +
    
    geom_ribbon(aes(ymin = Proportion * 100,
                    ymax = Proportion * 100),
                alpha = 0.2, color = NA) +
    
    geom_line(linewidth = 1.2) +
    geom_point(size = 2.5) +
    
    scale_color_manual(values = cols) +
    scale_fill_manual(values = cols) +
    
    scale_x_continuous(breaks = sort(unique(df$Year))) +
    
    labs(x = "Year", y = "Percentage (%)",
         fill = "Group", color = "Group") +
    
    theme_minimal(base_size = 16) +
    theme(
      panel.grid = element_blank(),
      legend.position = "top",
      axis.text = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      axis.line = element_line(color = "black")
    )
  
  ggsave(file.path(out_dir, paste0(o, "_Above4.png")),
         p, width = 8, height = 6,
         dpi = 600, bg = "transparent")
}