# Setup and Libraries
library(ggplot2)
library(dplyr)
library(tidyr)
library(socviz)
library(viridis)
library(cowplot)

# 1. Time Series: S&P 500 vs Monetary Base
# Reshaping data from wide to long
fredts_m <- fredts %>% 
  select(date, sp500_i, monbase_i) %>%
  pivot_longer(cols = c(sp500_i, monbase_i), names_to = "series", values_to = "score")

p1 <- ggplot(data = fredts_m, mapping = aes(x = date, y = score, color = series)) +
  geom_line() + 
  theme_minimal() +
  theme(legend.position = "top") +
  labs(x = "Date", y = "Index", color = "Series")

p2 <- ggplot(data = fredts, mapping = aes(x = date, y = sp500_i - monbase_i)) +
  geom_line() +
  theme_minimal() +
  labs(x = "Date", y = "Difference (S&P - Base)")

# Combine plots
plot_grid(p1, p2, nrow = 2, rel_heights = c(0.75, 0.25), align = "v")

# 2. Yahoo CEO (Mayer) Performance Path
p_yahoo <- ggplot(data = yahoo, mapping = aes(x = Employees, y = Revenue)) +
  geom_path(color = "gray80") +
  geom_text(aes(color = Mayer, label = Year), size = 3, fontface = "bold") +
  scale_y_continuous(labels = scales::dollar) +
  scale_x_continuous(labels = scales::comma) +
  labs(color = "Mayer is CEO",
       x = "Employees", y = "Revenue (Millions)",
       title = "Yahoo Employees vs Revenues, 2004-2014") +
  theme_bw() +
  theme(legend.position = "bottom")

# 3. Replacing Pie Charts: Student Debt
f_labs <- c(`Borrowers` = "Percent of\nall Borrowers",
            `Balances` = "Percent of\nall Balances")

ggplot(studebt, aes(y = pct/100, x = type, fill = Debtrc)) +
  geom_bar(stat = "identity", color = "white") +
  scale_x_discrete(labels = as_labeller(f_labs)) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  guides(fill = guide_legend(reverse = TRUE,
                             title.position = "top",
                             label.position = "bottom",
                             keywidth = 3,
                             nrow = 1)) +
  labs(x = NULL, y = NULL,
       fill = "Amount Owed (Thousands of $)",
       title = "Outstanding Student Loans",
       subtitle = "Better alternative to a pie chart",
       caption = "Source: FRB NY") +
  theme_minimal() +
  theme(legend.position = "top",
        axis.text.y = element_text(face = "bold", size = 12)) +
  coord_flip()