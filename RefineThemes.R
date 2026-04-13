library(ggthemes)
library(ggrepel)
library(ggplot2)
library(socviz)
library(dichromat)
library(tibble)

theme_set(theme_gray())

p <- ggplot(data = subset(asasec, Year == 2014),
            mapping = aes(x = Members, y = Revenues, label = Sname))

p + geom_point() + geom_smooth() 

## `geom_smooth()` using method = 'loess' and formula 'y ~ x'



p <- ggplot(data = subset(asasec, Year == 2014),
            mapping = aes(x = Members, y = Revenues, label = Sname))

p + geom_point(mapping = aes(color = Journal)) +
  geom_smooth(method = "lm")


####
p0 <- ggplot(data = subset(asasec, Year == 2014),
             mapping = aes(x = Members, y = Revenues, label = Sname))

p1 <- p0 + geom_smooth(method = "lm", se = FALSE, color = "gray80") +
  geom_point(mapping = aes(color = Journal)) 

p2 <- p1 + geom_text_repel(data=subset(asasec,Year == 2014 & Revenues > 7000),size = 2)

p2

####
p3 <- p2 + labs(x="Membership",
                y="Revenues",
                color = "Section has own Journal",
                title = "ASA Sections",
                subtitle = "2014 Calendar year.",
                caption = "Source: ASA annual report.")
p4 <- p3 + scale_y_continuous(labels = scales::dollar) +
  theme(legend.position = "bottom")

p4


###Use color to your advantage

##Let's check out some palettes

p <- ggplot(data = organdata,
            mapping = aes(x = roads, y = donors, color = world))
p + geom_point(size = 2) + scale_color_brewer(palette = "Set2") +
  theme(legend.position = "top")

p + geom_point(size = 2) + scale_color_brewer(palette = "Pastel2") +
  theme(legend.position = "top")

p + geom_point(size = 2) + scale_color_brewer(palette = "Dark2") +
  theme(legend.position = "top")

### Now let's refine our earlier plot to incorporate a color-blind friendly palette

cb_palette <- c("#999999", "#E69F00", "#56B4E9", "#009E73",
                "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

#if you want to see what each color looks like:
color_comp(cb_palette)

p4 + scale_color_manual(values = cb_palette) 


#let’s use RColorBrewer’s brewer.pal() function to get five colors from ggplot’s default palette.
################################################################################################
Default <- brewer.pal(5, "Set2")

#library(dichromat) needed

types <- c("deutan", "protan", "tritan")
names(types) <- c("Deuteronopia", "Protanopia", "Tritanopia")

color_table <- types %>%
  purrr::map(~ dichromat(Default, .x)) %>%
  as_tibble() %>%
  add_column(Default, .before = TRUE) #add_column comes from tibble

color_table

############################################################################################
#2016 Election again :) 
# Democrat Blue and Republican Red
############################################################################################
party_colors <- c("#2E74C0", "#CB454A")

p0 <- ggplot(data = subset(county_data,
                           flipped == "No"),
             mapping = aes(x = pop,
                           y = black/100))

p1 <- p0 + geom_point(alpha = 0.15, color = "gray50") +
  scale_x_log10(labels=scales::comma) 

p1
##############

p2 <- p1 + geom_point(data = subset(county_data,
                                    flipped == "Yes"),
                      mapping = aes(x = pop, y = black/100,
                                    color = partywinner16)) +
  scale_color_manual(values = party_colors)

p2
##############
# y-axis scale and the labels

p3 <- p2 + scale_y_continuous(labels=scales::percent) +
  labs(color = "County flipped to ... ",
       x = "County Population (log scale)",
       y = "Percent Black Population",
       title = "Flipped counties, 2016",
       caption = "Counties in gray did not flip.")

p3
##############
#Adding text

p4 <- p3 + geom_text_repel(data = subset(county_data,
                                         flipped == "Yes" &
                                           black  > 25),
                           mapping = aes(x = pop,
                                         y = black/100,
                                         label = state), size = 2)
p4 + theme_minimal() +
  theme(legend.position="top")

############################################################################################
#                             Themes                                                       #
############################################################################################

theme_set(theme_bw())
p4 + theme(legend.position="top")

theme_set(theme_dark())
p4 + theme(legend.position="top")

#library(ggthemes) if you don't have on the system. Please run the command below
#install.packages("ggthemes")

theme_set(theme_economist())
p4 + theme(legend.position="top")

theme_set(theme_wsj())

p4 + theme(plot.title = element_text(size = rel(0.6)), #rel() is used to specify sizes relative to the parent
           legend.title = element_text(size = rel(0.35)),
           plot.caption = element_text(size = rel(0.35)),
           legend.position = "top")


#Let's try some manual changes to refine, but before let's see how many parameter theme() can have :)
?theme()

p4 + theme(legend.position = "top") #here we don't modify title etc. Notice that it goes with the theme settings.

p4 + theme(legend.position = "top",
           plot.title = element_text(size=rel(2),
                                     lineheight=.5,
                                     family="Times",
                                     face="bold.italic",
                                     colour="orange"),
           axis.text.x = element_text(size=rel(1.1),
                                      family="Courier",
                                      face="bold",
                                      color="purple"))

############################################################################################


