# UNEMPLOYMENT ANALYSIS — CodeAlpha Internship Task 2

library(ggplot2)
library(reshape2)
library(scales)
library(gridExtra)

# Loading dataset
setwd("C:\\Users\\makhi\\Downloads")
df <- read.csv("Unemployment.csv", stringsAsFactors = FALSE)

# Cleaning column names
colnames(df) <- c("Region", "Date", "Frequency",
                  "Unemployment_Rate", "Employed",
                  "Labour_Participation_Rate", "Area")

# Trimming white spaces from all text columns
df$Region <- trimws(df$Region)
df$Date   <- trimws(df$Date)
df$Area   <- trimws(df$Area)

# Removing empty/blank rows (28 blank rows exist in this file)
df <- df[df$Date != "" & !is.na(df$Date), ]

# Converting Date string to proper Date type 
df$Date <- as.Date(df$Date, format = "%d-%m-%Y")

# Removing any remaining rows where date parsing failed
df <- df[!is.na(df$Date), ]

# Add helper columns
df$Month       <- as.numeric(format(df$Date, "%m"))
df$Year        <- as.numeric(format(df$Date, "%Y"))
df$Month_Label <- format(df$Date, "%b %Y")

cat(sprintf("   Rows: %d  |  Columns: %d\n", nrow(df), ncol(df)))


# Exploratory Data Analysis
cat("\n First 6 rows:\n")
print(head(df[, c("Region","Date","Area","Unemployment_Rate","Employed")]))

cat("\n Summary statistics:\n")
print(summary(df[, c("Unemployment_Rate","Employed","Labour_Participation_Rate")]))

cat("\n Missing values per column:\n")
print(colSums(is.na(df)))

cat(sprintf("\n🗺️  Unique States/Regions : %d\n", length(unique(df$Region))))
cat(sprintf("  Date range            : %s  to  %s\n",
            format(min(df$Date)), format(max(df$Date))))

cat("\n🌍 Area breakdown (Rural vs Urban):\n")
print(table(df$Area))


# 4. Key date markers which will help in writing code and classifying whether the period was
#pre-covid or post covid or during lockdown
# India announced lockdown on 25 March 2020
lockdown_date <- as.Date("2020-03-25")

# Label each row's period
df$Period <- ifelse(df$Date < as.Date("2020-03-01"),
                    "Pre-Covid\n(May 2019 – Feb 2020)",
                    ifelse(df$Date <= as.Date("2020-06-30"),
                           "During Lockdown\n(Mar – Jun 2020)",
                           "Recovery"))

df$Period <- factor(df$Period,
                    levels = c("Pre-Covid\n(May 2019 – Feb 2020)",
                               "During Lockdown\n(Mar – Jun 2020)"))


# VISUALIZATIONS

# PLOT 1 - National Unemployment Trend
# Average across all states and rural+urban per month
national <- aggregate(Unemployment_Rate ~ Date, data = df, FUN = mean)
national <- national[order(national$Date), ]

p1 <- ggplot(national, aes(x = Date, y = Unemployment_Rate)) +
  geom_line(color = "royalblue", linewidth = 1.3) +
  geom_point(color = "royalblue", size = 3.5, shape = 21,
             fill = "white", stroke = 2) +
  geom_vline(xintercept = as.numeric(lockdown_date),
             linetype = "dashed", color = "red", linewidth = 1) +
  annotate("text",
           x     = lockdown_date + 10,
           y     = max(national$Unemployment_Rate) * 0.96,
           label = "← Lockdown\n   (Mar 2020)",
           color = "red", size = 3.5, hjust = 0, fontface = "bold") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title    = "India: National Average Unemployment Rate (May 2019 – Jun 2020)",
       subtitle = "Clear spike visible after Covid-19 lockdown in April 2020",
       x = NULL, y = "Avg. Unemployment Rate (%)") +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(color = "grey"),
        axis.text.x   = element_text(angle = 40, hjust = 1))
print(p1)


#  PLOT 2 — Rural vs Urban Trend
area_trend <- aggregate(Unemployment_Rate ~ Date + Area, data = df, FUN = mean)

p2 <- ggplot(area_trend, aes(x = Date, y = Unemployment_Rate,
                               color = Area, group = Area)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  geom_vline(xintercept = as.numeric(lockdown_date),
             linetype = "dashed", color = "grey", linewidth = 0.8) +
  annotate("text", x = lockdown_date + 8,
           y = max(area_trend$Unemployment_Rate) * 0.95,
           label = "Lockdown →", color = "grey3", size = 3.3, hjust = 0) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  scale_color_manual(values = c("Rural" = "green", "Urban" = "blue")) +
  labs(title    = "Rural vs Urban Unemployment Rate (May 2019 – Jun 2020)",
       subtitle = "Urban areas were hit much harder by the lockdown",
       x = NULL, y = "Avg. Unemployment Rate (%)", color = "Area") +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(color = "grey"),
        axis.text.x   = element_text(angle = 40, hjust = 1))

print(p2)


# PLOT 3 — Heatmap: State × Month
heat_data <- aggregate(Unemployment_Rate ~ Region + Date,
                       data = df, FUN = mean)
heat_data <- heat_data[order(heat_data$Date), ]

month_order <- unique(format(sort(unique(heat_data$Date)), "%b %Y"))
heat_data$Month_Label <- factor(format(heat_data$Date, "%b %Y"),
                                 levels = month_order)

p5 <- ggplot(heat_data, aes(x = Month_Label, y = Region,
                              fill = Unemployment_Rate)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_gradient2(low      = "green",
                       mid      = "orange",
                       high     = "red",
                       midpoint = 15,
                       name     = "Rate (%)") +
  labs(title    = "Heatmap: Unemployment Rate by State and Month",
       subtitle = "Red = high unemployment | Green = low unemployment",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 8) +
  theme(plot.title    = element_text(face = "bold", size = 13),
        plot.subtitle = element_text(color = "grey40"),
        axis.text.x   = element_text(angle = 40, hjust = 1),
        axis.text.y   = element_text(size = 7))

print(p5)


# KEY INSIGHTS SUMMARY 
pre_avg  <- mean(df$Unemployment_Rate[df$Period == "Pre-Covid\n(May 2019 – Feb 2020)"],
                 na.rm = TRUE)
lock_avg <- mean(df$Unemployment_Rate[df$Period == "During Lockdown\n(Mar – Jun 2020)"],
                 na.rm = TRUE)


peak_row    <- df[which.max(df$Unemployment_Rate), ]

cat(" KEY INSIGHTS\n")
cat(sprintf(" Pre-Covid avg unemployment     : %.2f%%\n", pre_avg))
cat(sprintf(" During-Lockdown avg unemployment: %.2f%%\n", lock_avg))
cat(sprintf(" Increase due to Covid          : +%.2f%%\n", lock_avg - pre_avg))
cat(sprintf(" Highest single reading         : %.1f%% (%s, %s)\n",
            peak_row$Unemployment_Rate,
            peak_row$Region,
            format(peak_row$Date, "%b %Y")))
