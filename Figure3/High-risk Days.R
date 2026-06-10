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
# CI + Outcome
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
      str_remove("_Greater_Equal_4") %>%
      str_remove("_Greater_7")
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
# Plot loop (UNIFIED)
# =========================
for (o in unique(data$Outcome)) {
  
  df <- data[Outcome == o]
  
  p <- ggplot(df, aes(x = Year,
                      y = Proportion * 100,
                      group = CityGroup_en,
                      color = CityGroup_en,
                      fill = CityGroup_en)) +
    
    geom_ribbon(aes(ymin = Proportion * 100,
                    ymax = Proportion * 100),
                alpha = 0.2, color = NA) +
    
    geom_line(linewidth = 1.2) +
    geom_point(size = 2.5) +
    
    scale_color_manual(values = cols) +
    scale_fill_manual(values = cols) +
    
    scale_x_continuous(breaks = sort(unique(df$Year))) +
    
    labs(x = "Year",
         y = "Percentage (%)",
         color = "Group",
         fill = "Group") +
    
    theme_minimal(base_size = 16) +
    theme(
      panel.grid = element_blank(),
      legend.position = "top",
      axis.text = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      axis.line = element_line(color = "black")
    )
  
  ggsave(file.path(out_dir, paste0(o, ".png")),
         p, width = 8, height = 6,
         dpi = 600, bg = "transparent")
}