install(palmerpinguins) # install package
library(palmerpenguins) # load package
library(ggplot2)

############################################################################

# AIM: investigate possible relations between mass and flipper length
  # a) between 3 different species
  # b) between different islands

############################################################################
##### 0. data preparation
pengus <- palmerpenguins::penguins # load file
pengus_complete <- pengus[complete.cases(pengus), ] # remove rows with missing values

Adalie <- pengus_complete[pengus_complete$species == "Adelie", ]
Chinstrap <- pengus_complete[pengus_complete$species == "Chinstrap", ]
Gentoo <- pengus_complete[pengus_complete$species == "Gentoo", ]

# plot body mass as a function of flipper length for Adalie Penguins
scatter_mass_flength_Adalie <- ggplot(Adalie, aes(x = `flipper_length_mm`, y = `body_mass_g`, colour = island, shape = island)) +
  geom_point() +
  guides(color = guide_legend(title = "island")) +
  labs(x = "Flipper Length [mm]", y = "Body Mass [g]", color= "island", shape = "island") +
  theme_bw() +
  theme(axis.line = element_line(colour = "black"),
        panel.grid.minor = element_blank(),
        panel.border = element_blank())+
  theme(axis.line = element_line(color = 'black')) +
  scale_colour_manual(values = c("blue", "lightblue", "darkblue"))

scatter_mass_flength_Adalie+stat_smooth(method= "lm", formula= (y ~ x), se=TRUE, aes(group = 1))  + ggtitle("Body Mass of Adalie Penguins as a Function of the Flipper Length") + theme(plot.title = element_text(hjust=0.5))

# plot body mass as a function of flipper length for Chinstrap Penguins
scatter_mass_flength_Chinstrap <- ggplot(Chinstrap, aes(x = `flipper_length_mm`, y = `body_mass_g`, colour = island, shape = island)) +
  geom_point() +
  guides(color = guide_legend(title = "island")) +
  labs(x = "Flipper Length [mm]", y = "Body Mass [g]", color= "island", shape = "island") +
  theme_bw() +
  theme(axis.line = element_line(colour = "black"),
        panel.grid.minor = element_blank(),
        panel.border = element_blank())+
  theme(axis.line = element_line(color = 'black')) +
  scale_colour_manual(values = c("blue", "lightblue", "darkblue"))

scatter_mass_flength_Chinstrap+stat_smooth(method= "lm", formula= (y ~ x), se=TRUE, aes(group = 1))  + ggtitle("Body Mass of Chinstrap Penguins as a Function of the Flipper Length") + theme(plot.title = element_text(hjust=0.5))

# plot body mass as a function of flipper length for Gentoo Penguins
scatter_mass_flength_Gentoo <- ggplot(Gentoo, aes(x = `flipper_length_mm`, y = `body_mass_g`, colour = island, shape = island)) +
  geom_point() +
  guides(color = guide_legend(title = "island")) +
  labs(x = "Flipper Length [mm]", y = "Body Mass [g]", color= "island", shape = "island") +
  theme_bw() +
  theme(axis.line = element_line(colour = "black"),
        panel.grid.minor = element_blank(),
        panel.border = element_blank())+
  theme(axis.line = element_line(color = 'black')) +
  scale_colour_manual(values = c("blue", "lightblue", "darkblue"))

scatter_mass_flength_Gentoo+stat_smooth(method= "lm", formula= (y ~ x), se=TRUE, aes(group = 1))  + ggtitle("Body Mass of Gentoo Penguins as a Function of the Flipper Length") + theme(plot.title = element_text(hjust=0.5))

#blabla
