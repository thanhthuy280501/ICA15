# Setup and Libraries
library(ggplot2)
library(ggthemes)
library(ggrepel)
library(socviz)
library(dichromat)
library(tibble)
library(RColorBrewer)

# 1. ASA Section Revenue Plot
theme_set(theme_gray())

p0 <- ggplot(data = subset(asasec, Year == 2014),
             mapping = aes(x = Members, y = Revenues, label = Sname))

p_final <- p0 + 
  geom_smooth(method = "lm", se = FALSE, color = "gray80") +
  geom_point(mapping = aes(color = Journal)) +
  geom_text_repel(data = subset(asasec, Year == 2014 & Revenues > 7000), size = 2) +
  labs(x = "Membership",
       y = "Revenues",
       color = "Section has own Journal",
       title = "ASA Sections",
       subtitle = "2014 Calendar year.",
       caption = "Source: ASA annual report.") +
  scale_y_continuous(labels = scales::dollar) +
  theme(legend.position = "bottom")

# Apply Color Blind Palette to ASA Plot
cb_palette <- c("#999999", "#E69F00", "#56B4E9", "#009E73",
                "#F0E442", "#0072B2", "#D55E00", "#CC79A7")
p_final + scale_color_manual(values = cb_palette)

# 2. 2016 Election Flipped Counties
party_colors <- c("#2E74C0", "#CB454A")

p_election <- ggplot(data = subset(county_data, flipped == "No"),
                     mapping = aes(x = pop, y = black/100)) +
  geom_point(alpha = 0.15, color = "gray50") +
  scale_x_log10(labels = scales::comma) +
  geom_point(data = subset(county_data, flipped == "Yes"),
             mapping = aes(x = pop, y = black/100, color = partywinner16)) +
  scale_color_manual(values = party_colors) +
  scale_y_continuous(labels = scales::percent) +
  labs(color = "County flipped to ... ",
       x = "County Population (log scale)",
       y = "Percent Black Population",
       title = "Flipped counties, 2016",
       caption = "Counties in gray did not flip.") +
  geom_text_repel(data = subset(county_data, flipped == "Yes" & black > 25),
                  mapping = aes(label = state), size = 2) +
  theme_minimal() +
  theme(legend.position = "top")

# 3. REQUESTED: Bluejay Visualization with WSJ Theme
# Ensure data is loaded
data(blue_jays)
p_bluejay <- ggplot(data = blue_jays, 
                    mapping = aes(x = BillDepth, y = BillWidth, color = KnownSex)) +
  geom_point(size = 3, alpha = 0.8) +
  theme_wsj() + # Wall Street Journal Theme
  scale_color_manual(values = c("#2E74C0", "#CB454A")) + # Custom colors
  labs(x = "Bill Depth (mm)",
       y = "Bill Width (mm)",
       color = "Sex",
       title = "Blue Jay Bill Dimensions",
       subtitle = "Data from the WSJ aesthetic style",
       caption = "Source: socviz package") +
  theme(plot.title = element_text(size = rel(0.6)), 
        legend.title = element_text(size = rel(0.35)),
        plot.caption = element_text(size = rel(0.35)),
        legend.position = "top")

print(p_bluejay)