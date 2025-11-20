library(ggplot2)
library(dplyr)
library(readxl)
library(patchwork)

# Read excel file
df <- read_excel("masslength.xlsx")

# For fixing column names 
names(df) <- trimws(names(df))  # remove any extra spaces
names(df)  # check exact column names

# Convert Mass and Length to numeric just in case
df$Mass <- as.numeric(df$Mass)
df$Length <- as.numeric(df$Length)  

# Make Treatment a factor with my specific order (Control, Lidocaine, MS-222, and 2-PE)
df$Treatment <- factor(df$Treatment, levels = c("Control", "Lidocaine", "MS-222", "2-PE"))

# Mass data plot
mass_plot <- ggplot(df, aes(x = Treatment, y = Mass, fill = Treatment)) +
  stat_summary(fun = mean, geom = "bar", color = "black", width = 0.7) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  labs(y = "Mass (g)", x = "Treatment") +
  theme_classic() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 10, angle = 40, hjust = 1, margin = margin(t = 6)), 
    axis.text.y = element_text(size = 10),
    axis.title = element_text(size = 10)
  )

# Length data plot
length_plot <- ggplot(df, aes(x = Treatment, y = length, fill = Treatment)) +
  stat_summary(fun = mean, geom = "bar", color = "black", width = 0.7) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
  labs(y = "Length (cm)", x = "Treatment") +
  theme_classic() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(size = 10, angle = 40, hjust = 1, margin = margin(t = 4)),
    axis.text.y = element_text(size = 10),
    axis.title = element_text(size = 10)
  )


# Merge the mass and length plots side by side
merged_plot <- mass_plot + length_plot

# 7. Display merged plot
print(merged_plot)

#################################################################################################

#For running statistical analysis 
# ANOVA for Mass
anova_mass <- aov(Mass ~ Treatment, data = df)
summary(anova_mass)

# ANOVA for Length
anova_length <- aov(length ~ Treatment, data = df)
summary(anova_length)

#for significantly different anova results
TukeyHSD(anova_mass)
TukeyHSD(anova_length)


