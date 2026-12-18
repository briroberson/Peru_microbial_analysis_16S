#save the theme so that it can be used for all the plots by just typing '+theme
# instead of having to include all of these lines
theme<-theme(
      plot.title = element_text(size = 16, hjust = 0.5),
      axis.title.y = element_text(face="bold", size = 18), 
      axis.text.y = element_text(size = 10),
      axis.title.x = element_text(size = 18, face = "bold",color = "black"),
      axis.text.x=element_text(size=10),
      plot.margin = unit(c(0.1,0.1,0,0.1),"cm"))

library(plyr)
library(heatmaply)
library(gplots)
library(dendextend)
library(colorspace)
library(scales)
library(reshape)
library(funrar)
library(mctoolsr)
library(rvg)
library(officer)
library(RColorBrewer)
library(patchwork)
library(cowplot)
library(ggrepel)
library(ggtext)


## Elevation plots----
#requires that you load in the metadata and phyloseq, then 
#run step 4a. Alpha diversity calculations and then the first line
# of 4c & 4d to get the metadata files 

# Note: this uses both replicates (three in some RGM cases)
#Wet subset Richness RGM only----
wetrichel<-ggplot(metadata_wet_RGM, aes(x=elevation, y=Observed, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c("#4DD7CE","#9C6EB0"))+
  labs(title='Wet Richness', tag = "(a)", x = "Elevation", y = "Prokaryote richness", color = "Substrate type")+
  ggtitle("16s") +
  scale_color_manual(
    values = c(control = "#4DD7CE", latrine = "#9C6EB0"),
    labels = c(
      control = "Reference",
      latrine = "Latrine"
    )
  ) +
  theme+
  theme_bw() + 
  theme(strip.text = element_text(face = "bold", size = 16), 
        legend.title = element_text(size = 14, face = "bold"), 
        legend.text = element_text(size = 12, face = "bold"), 
        plot.title = element_text(size = 16, hjust = 0.5),
        axis.title.y = element_text(face="bold", size = 18), 
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        axis.title.x = element_text(size = 18, face = "bold", color = "black"),
        plot.margin = unit(c(0.1,0.1,0,0.1),"cm"))+
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"), 
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) + 
  theme(
    legend.position = c(0.98, 0.98),
    legend.justification = c(1, 1),
    legend.background = element_rect(
      fill = "white",
      colour = "black"
    )
  )
wetrichel

#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = wetrichel)

officer::read_pptx() %>%
  # add slide 
officer::add_slide() %>%
  # specify object and location of object 
officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
base::print(
  target = "F:\\Research\\16S_Soil\\Plots\\wetrichel.pptx") #specify file path. powerpoint should not be made already, this makes it for you


#Wet subset Shannon----
wetshanel<-ggplot(metadata_wet, aes(x=elevation, y=Shannon, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  labs(title='Wet Shannon')+ 
  theme+
  theme_bw()
wetshanel
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = wetshanel)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\wetshanel.pptx") #specify file path. powerpoint should not be made already, this makes it for you


#Wet subset Inv Simpson----
ggplot(metadata_wet, aes(x=elevation, y=InvSimpson, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='Wet Inv Simpson')


# Wet subset Pielou ----
ggplot(metadata_wet, aes(x=elevation, y=Pielou, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='Wet Pielou')


# RGM wet richness elevation----
ggplot(metaWetRGM_both, aes(x=elevation, y=Observed, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  labs(title='Wet RGM Richness')+
  theme+
  theme_bw()

# RGM subset Richness----
ggplot(metadata_RGM, aes(x=elevation, y=Observed, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='RGM Richness')

# RGM subset Shannon----
ggplot(metadata_RGM, aes(x=elevation, y=Shannon, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  labs(title='RGM Shannon')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()

# RGM subset Inv Simpson----
ggplot(metadata_RGM, aes(x=elevation, y=InvSimpson, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  labs(title='RGM Inv Simpson')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()







# RGM Dry Richness----
ggplot(metaDryRGM_both, aes(x=elevation, y=Observed, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='RGM Dry Richness')

# RGM Dry Shannon----
ggplot(metaDryRGM_both, aes(x=elevation, y=Shannon, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='RGM Dry Shannon')

# RGM Dry Inv Simpson----
ggplot(metaDryRGM_both, aes(x=elevation, y=InvSimpson, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='RGM Dry Inv Simpson')

# RGM Dry Pielou ----
ggplot(metaDryRGM_both, aes(x=elevation, y=Pielou, color=treatment))+
  geom_point()+
  geom_smooth(method='lm')+
  scale_color_manual(values=c('cyan3','purple3'))+
  theme+
  theme_bw()+
  labs(title='RGM Dry Pielou')

###RAI 
ggplot(critter_wet, aes(x=Vicuna.RAI, y=Observed, color = elevation)) + 
  geom_point(size = 3, aes(color = elevation), alpha = 0.7) + 
  geom_smooth(method = 'lm', color = "purple3", fill = "purple3", alpha = 0.2) + 
  scale_color_gradient(low = 'lightgray', high = 'black') + 
  labs(title = "RAI v prokaryote richness") + 
  theme+
  theme_bw()

ggplot(critter_wet, aes(x=elevation, y=Observed, color = Vicuna.RAI)) + 
  geom_point(size = 3, aes(color = Vicuna.RAI)) + 
  geom_smooth(method = 'lm', color = "black", fill = "lightgray", alpha = 0.2) + 
  scale_color_gradient(low = '#2b83ba', high = '#d7191c') + 
  labs(title = "RAI v prokaryote richness") + 
  theme+
  theme_bw()

ggplot(critter_wet_split, aes(x=Vicuna.RAI, y=Observed, color = Vicuna.RAI)) + 
  geom_point(size = 3, aes(color = Vicuna.RAI)) + 
  geom_smooth(method = 'lm', color = "black", fill = "lightgray", alpha = 0.2) + 
  scale_color_gradient(low = '#2b83ba', high = '#d7191c') + 
  labs(title = "RAI v prokaryote richness") + 
  facet_wrap(~elev_group) + 
  theme+
  theme_bw()


  #or 3d 
library (plotly)
rai_3d_wet <- plot_ly(critter_wet, x = ~Vicuna.RAI, y = ~elevation, z = ~Observed, 
        type = "scatter3d", mode = "markers", color = ~Observed, 
        colors = c("#2b83ba", "#d7191c")) %>%
  layout(scene = list(
    xaxis = list(title = 'Vicuna RAI'), 
    yaxis = list(title = 'Elevation'), 
    zaxis = list(title = "Pro richness")
  ))
rai_3d_wet
htmlwidgets::saveWidget(rai_3d_wet, "rai_3d_wet.html")

#or split into two groups
critter_wet_split <- critter_wet %>%
  mutate(elev_group = ifelse(
    elevation <= 5300,
    "Low elevation",
    "High elevation"))

# extract slope p values 
slopes <- emtrends(m_wet_vrai_both2, ~ elev_group, var = "Vicuna.RAI")
summary(slopes, infer = TRUE)   # gives estimate, CI, and p-value per group

crit_slopes_df <- 
  data.frame(
  elev_group = 
    c("Low elevation", "High elevation"),
  label = 
    c("β = 92.6, p = 0.002*", "β = -11.3, p = 0.56"))  # fill in from emtrends output

critter_wet_split2$elev_group <- factor(
  critter_wet_split2$elev_group,
  levels = c("Low elevation", "High elevation")
)

ggplot(critter_wet_split2, aes(x = Vicuna.RAI, y = Observed)) + 
  geom_point(size = 3, aes(color = elevation)) + 
  scale_color_gradient(
    low = "dodgerblue1",
    high = "darkorange" ,
    name = "Elevation") +
  ggnewscale::new_scale_color() +
  geom_smooth(
    aes(color = elev_group, fill = elev_group),
    method = "lm",
    alpha = 0.3 , linewidth = 1.5) +
  scale_color_manual(
    values = c(
      "Low elevation" = "dodgerblue1",
      "High elevation" = "darkorange"
    ),
    name = "Elevation group"
  ) +
  scale_fill_manual(
    values = c(
      "Low elevation" = "dodgerblue1",
      "High elevation" = "darkorange"
    ),
    guide = "none"
  ) +
  #facet_wrap(~elev_group) +
  labs(
    tag = "(a)",
    x = "RAI",
    y = "Prokaryote richness") +
  # geom_text(
  #  data = crit_slopes_df,
  #  aes(x = -Inf, y = Inf, label = label),
  #  hjust = -0.1, vjust = 1.5,
  # inherit.aes = FALSE,
  # fontface = "bold", size = 5
  # ) +
  theme_bw() +
  theme(strip.text = element_text(face = "bold", size = 16), 
        legend.title = element_text(size = 14, face = "bold"), 
        legend.text = element_text(size = 12, face = "bold"), 
        plot.title = element_text(size = 16, hjust = 0.5),
        axis.title.y = element_text(face="bold", size = 18), 
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        axis.title.x = element_text(size = 18, face = "bold", color = "black"),
        plot.margin = unit(c(0.1,0.1,0,0.1),"cm")) + 
  theme(
    plot.tag = element_text(face = "bold", size = 18),
    plot.tag.position = c(0.011, 0.98)) 
#export 1000 x 600


## Alpha diversity plot----
## Richness ----
wetrich<-ggplot(metadata_wet, aes(treatment, Observed)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = "ASV Richness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  theme_bw() +
  theme+
  facet_wrap(~soilAge) #so that it shows two panels, one for each soil age
wetrich
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = wetrich)

officer::read_pptx() %>%
  # add slide 
officer::add_slide() %>%
  # specify object and location of object 
officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
base::print(
  target = "F:\\Research\\github\\Peru_microbial_analysis_16s\\16s_ASVplots.pptx")





### Shannon----
ggplot(metadata_wet, aes(treatment, Shannon)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4, aes(color=elevation), alpha = .7) +
  labs(x = NULL, y = "Shannon's Diversity", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme+
  facet_wrap(~soilAge)

### Inv Simpson ----
ggplot(metadata_wet, aes(treatment, InvSimpson)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4, aes(color=elevation), alpha = .7) +
  labs(x = NULL, y = "Inverse Simpson's", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme+
  facet_wrap(~soilAge)


### Pielou ----
ggplot(metadata_wet, aes(treatment, Pielou)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4, aes(color=elevation), alpha = .7) +
  labs(x = NULL, y = "Pielou Evenness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme+
  facet_wrap(~soilAge)


### RGM subset----
## Richness ----
ggplot(metadata_RGM, aes(treatment, Observed)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = "ASV Richness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  #scale_x_discrete(limits = rev(levels(meta16$Description))) +
  theme_bw() +
  theme+
  facet_wrap(~`month-collected`)

## Shannon ----
ggplot(metadata_RGM, aes(treatment, Shannon)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = "Shannon's Diversity", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  #scale_x_discrete(limits = rev(levels(meta16$Description))) +
  theme_bw() +
  theme+
  facet_wrap(~`month-collected`)

## Inv Simpson----
ggplot(metadata_RGM, aes(treatment, InvSimpson)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = "Inverse Simpson's", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  #scale_x_discrete(limits = rev(levels(meta16$Description))) +
  theme_bw() +
  theme+
  facet_wrap(~`month-collected`)












## RGM Dry Richness----
 
ggplot(metaDryRGM_both, aes(treatment, Observed)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment), outliers=F) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = "ASV Richness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme+
  facet_wrap(~`month-collected`)

## RGM Dry Shannon----
  ggplot(metaDryRGM_both, aes(treatment, Shannon)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment), outliers=F) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = "Shannon",title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme

## RGM Dry Inv Simpson----
  ggplot(metaDryRGM_both, aes(treatment, InvSimpson)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment), outliers=F) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = " Inv Simpson", title='a) 16S Alpha Diversity') +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme

## RGM Dry Pielou----
  ggplot(metaDryRGM_both, aes(treatment, Pielou)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment), outliers=F) +
  geom_point(size = 4,aes(color=elevation), alpha = 0.5) +
  labs(x = NULL, y = " Pielou") +
  scale_fill_manual(values=c('cyan3','purple3'))+
  scale_color_gradient(low='lightgray', high='black')+
  theme_bw() +
  theme




### Chronosequence plots----
## Wet subset Richness----
ggplot(metadata_wet, aes(class, Observed)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = "ASV Richness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  theme_bw() +
  theme+
  theme(axis.text.x=element_text(angle=60, vjust=.5))+
  facet_wrap(~treatment, nrow=1)

#or grouped by class 

#sample size label
n_latrines <- metadata_wet %>%
  filter(treatment == "latrine") %>%
  group_by(class) %>%
  summarise(n = n_distinct(latrine), .groups = "drop") %>%
  mutate(class_label = paste0(class, "\n(n = ", n, ")"))


wetrich_chrono_plot <- ggplot(metadata_wet, aes(treatment, Observed)) +
  geom_boxplot(aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = NULL, tag = "(c)") +
  scale_fill_manual(values=c("#4DD7CE","#9C6EB0"), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  scale_x_discrete(labels = c(
    control = "Reference",
    latrine = "Latrine")) +
  labs(color = "Elevation") + 
  ggtitle("16s") + 
  geom_text(
    data = n_latrines,
    aes(x = 1.5, y = Inf, label = paste0("n = ", n)),
    inherit.aes = FALSE,
    vjust = 2,
    size = 5,  fontface = "bold"
  ) + 
  theme_bw() +
  theme(strip.text = element_text(face = "bold", size = 16), 
        legend.title = element_text(size = 14, face = "bold"), 
        legend.text = element_text(size = 12, face = "bold"), 
        plot.title = element_text(size = 16, hjust = 0.5),
        axis.title.y = element_text(face="bold", size = 18), 
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        axis.title.x = element_text(size = 18, face = "bold", color = "black"),
        plot.margin = unit(c(0.1,0.1,0,0.1),"cm"))+
  facet_wrap(~class, nrow = 1) + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"), 
    plot.tag = element_text(face = "bold", size = 18),
    plot.tag.position = c(0.02, 0.99)) 
wetrich_chrono_plot


#combine with wet richness regression plot
wetrichel + wetrich_chrono_plot

#export 1800 x 800 or 1800 x 600

# for sicb
ggplot(metadata_wet, aes(treatment, Observed)) +
  geom_boxplot(aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = NULL) +
  scale_fill_manual(values=c("#4DD7CE","#9C6EB0"), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  scale_x_discrete(labels = c(
    control = "Reference",
    latrine = "Latrine")) +
  labs(color = "Elevation") + 
  ggtitle("Prokaryote ASV richness") + 
  geom_text(
    data = n_latrines,
    aes(x = 1.5, y = Inf, label = paste0("n = ", n)),
    inherit.aes = FALSE,
    vjust = 2,
    size = 5,  fontface = "bold"
  ) + 
  theme_bw() +
  theme(strip.text = element_text(face = "bold", size = 16), 
        legend.title = element_text(size = 14, face = "bold"), 
        legend.text = element_text(size = 12, face = "bold"), 
        plot.title = element_text(size = 16, hjust = 0.5),
        axis.title.y = element_text(face="bold", size = 18), 
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        axis.title.x = element_text(size = 18, face = "bold", color = "black"),
        plot.margin = unit(c(0.1,0.1,0,0.1),"cm"))+
  facet_wrap(~class, nrow = 1) + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"), 
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 



# only recent class for graphical abstract: 
wetrich_chrono_abstract <- ggplot(
  dplyr::filter(metadata_wet2, class == "1984-2024"),
  aes(treatment, Observed)
) + geom_boxplot(aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = NULL) +
  scale_fill_manual(values=c("#4DD7CE","#9C6EB0"), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  scale_x_discrete(labels = c(
    control = "Reference",
    latrine = "Latrine")) +
  labs(color = "Elevation") + 
  ggtitle("16S") + 
  facet_wrap(~class) + 
  theme_bw() +
  theme(strip.text = element_text(face = "bold", size = 16), 
        legend.title = element_text(size = 14, face = "bold"), 
        legend.text = element_text(size = 12, face = "bold"), 
        plot.title = element_text(size = 16, hjust = 0.5),
        axis.title.y = element_text(face="bold", size = 18), 
        axis.text.x = element_text(size = 16),
        axis.text.y = element_text(size = 16),
        axis.title.x = element_text(size = 18, face = "bold", color = "black"),
        plot.margin = unit(c(0.1,0.1,0,0.1),"cm"))+
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"), 
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 
wetrich_chrono_abstract


## Wet subset Shannon----
ggplot(metadata_wet, aes(treatment, Shannon)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = "Shannon Diversity", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  theme_bw() +
  theme+
  theme(axis.text.x=element_text(angle=60, vjust=.5))+
  facet_wrap(~class, nrow=1)

## Dry Richness----
ggplot(metaDryRGM_both, aes(class, Observed)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = "ASV Richness", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  theme_bw() +
  theme+
  theme(axis.text.x=element_text(angle=60, vjust=.5))+
  facet_wrap(~treatment)

#or by class 
dryrich_chrono_plot <- ggplot(metaDryRGM_both, aes(treatment, Observed)) +
  geom_boxplot(aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = NULL, title = "b)") +
  scale_fill_manual(values=c("#68CDA8","#9C6EB0"), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  scale_x_discrete(labels = c(
    control = "Reference",
    latrine = "Latrine")) +
  theme_bw() +
  theme+
  facet_wrap(~class, nrow = 1)

##Dry Subset Shannon----
ggplot(metaDryRGM_both, aes(treatment, Shannon)) +
  geom_boxplot(alpha = 0.5, aes(fill=treatment)) + #adds boxplot
  geom_point(size = 3, aes(color=elevation), alpha = .7) + #adds the individual points
  labs(x = NULL, y = "Shannon Diversity", title = "a) 16S Alpha Diversity") +
  scale_fill_manual(values=c('cyan3','purple3'), guide='none')+ #colors the two different treatments
  scale_color_gradient(low='lightgray', high='black')+ #colors elevation so low values are lighter
  theme_bw() +
  theme+
  theme(axis.text.x=element_text(angle=60, vjust=.5))+
  facet_wrap(~class)

#plot both richness together 
wetrich_chrono_plot + dryrich_chrono_plot


## PCoA plot----
# requires that you run the NECESSARY steps under Beta Diversity to get the 
# subsetted wet and rgm data files

####### all wet----
#get asv table and transpose
asvW<- as.data.frame(otu_table(filt_rare_wet2))
tasvW <- data.frame(t(asvW), check.names = F)

#calculate the pcoa
pcoaW<-cmdscale(d=distance(filt_rare_wet2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorW<-as.data.frame(wascores(x = pcoaW$points, w = tasvW))

#add the scores to the metadata
metadata_wet2$axis01<- vegan::scores(pcoaW)[,1]
metadata_wet2$axis02<- vegan::scores(pcoaW)[,2]

#use this function to calculate the hulls
find_hull <- function(df) df[chull(df$axis01, df$axis02),]
micro.hullsW <- ddply(metadata_wet2, "trt_soilAge", find_hull)

#plot it
wetbeta<-ggplot(metadata_wet2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsW, 
               aes(colour = trt_soilAge, fill = trt_soilAge), alpha = 0.1, show.legend = F) +
  #geom_segment(aes(x=0, xend=V1, y=0, yend=V2), data=spscorW, arrow=arrow())+
  geom_point(size = 2, aes(colour = trt_soilAge)) +
  scale_color_manual(labels=c('LIA Control','RGM Control','LIA Latrine','RGM Latrine'),
                       values=c('cyan4', 'cyan2', 'purple4', 'purple1'))+
  scale_fill_manual(values=c('cyan4', 'cyan2', 'purple4', 'purple1'))+
  xlab("PCoA 1") +
  ylab("PCoA 2") +
  labs(colour = "Treatment & Soil Age", title='by Soil Age') +
  theme_bw() +
  theme
wetbeta
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = wetbeta)

pres<-officer::read_pptx("F:\\Research\\github\\Peru_microbial_analysis_16s\\16s_ASVplots.pptx") %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) 
print(pres, target = "F:\\Research\\github\\Peru_microbial_analysis_16s\\16s_ASVplots.pptx") 


#the geom_segment code is used to add arrows to the plot. currently, it is plotting all
# asvs (the whole spscorW dataframe). to plot specific ones, you can subset the spscorW data frame
# by making a list of the ASVs that you want (from multipatt, simper, distance, etc.)
# and then do spscorW[names of ASVs you want,]


####### wet chronosequence----
#get asv table and transpose
asvW<- as.data.frame(otu_table(filt_rare_wet2))
tasvW <- data.frame(t(asvW), check.names = F)

#calculate the pcoa
pcoaW<-cmdscale(d=distance(filt_rare_wet2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorW<-as.data.frame(wascores(x = pcoaW$points, w = tasvW))
#subset to top 10 significant asvs from simper to plot 
spscorW$ASV <- rownames(spscorW)
spscorW_top10 <- spscorW %>%
  dplyr::filter(ASV %in% simper_chronoW_top10$ASV)
#add taxonomy 
tax_df <- as.data.frame(phyloseq::tax_table(filt_rare_wet2)) %>%
  tibble::rownames_to_column("ASV")
spscorW_top10 <- spscorW_top10 %>%
  dplyr::left_join(tax_df, by = "ASV")
#select lowest assigned taxonomy
spscorW_top10 <- spscorW_top10 %>%
  mutate(
    tax_label = case_when(
      !Genus %in% c("Incertae_Sedis", "Subgroup_10") ~ Genus,
      Family != "Incertae_Sedis" ~ Family,
      Order != "Incertae_Sedis" ~ Order,
      Class != "Incertae_Sedis" ~ Class,
      TRUE ~ Phylum
    )
  )

#add the scores to the metadata
metadata_wet2$axis01<- vegan::scores(pcoaW)[,1]
metadata_wet2$axis02<- vegan::scores(pcoaW)[,2]

#use this function to calculate the hulls
find_hull <- function(df) df[chull(df$axis01, df$axis02),]
micro.hullsW <- ddply(metadata_wet2, "trt_class", find_hull)

#plot!
#labels
class_labels <- c(
  "control_LIA" = "LIA Reference",
  "control_LIA-1931" = "LIA–1931 Reference",
  "control_1931-1962" = "1931–1962 Reference",
  "control_1984-2024" = "1984–2024 Reference",
  "latrine_LIA" = "LIA Latrine",
  "latrine_LIA-1931" = "LIA–1931 Latrine",
  "latrine_1931-1962" = "1931–1962 Latrine",
  "latrine_1984-2024" = "1984–2024 Latrine")
#colors
control_cols <- c("#9ACD32", "#4ACD66", "#59DAA2","#4DD7CE")
latrine_cols <- c("#F7A7A0", "#D682BA","#C15BC7","#9C6EB0")

control_cols <- c("#ffeb3b",  "springgreen2",  "dodgerblue", "#4DD7CE" )
latrine_cols <- c("darkorange", "#FA555B","deeppink3","#9C6EB0")

control_cols <- c("#4CA855",  "springgreen2",  "dodgerblue", "#4DD7CE" )
latrine_cols <- c("#ffeb3b", "darkorange","deeppink3","#9C6EB0")

pcoa_cols2 <- c(
  "control_LIA"       = control_cols[1],
  "control_LIA-1931"  = control_cols[2],
  "control_1931-1962" = control_cols[3],
  "control_1984-2024" = control_cols[4],
  
  "latrine_LIA"       = latrine_cols[1],
  "latrine_LIA-1931"  = latrine_cols[2],
  "latrine_1931-1962" = latrine_cols[3],
  "latrine_1984-2024" = latrine_cols[4])
#axis %s variation explained
var_exp <- round(100 * pcoaW$eig / sum(pcoaW$eig[pcoaW$eig > 0]), 1)


wetbeta_chrono<-ggplot(metadata_wet2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsW, 
               aes(colour = trt_class, fill = trt_class, linetype = trt_class), alpha = 0.4, linejoin = "round", show.legend = F) +
  geom_segment(aes(x=0, xend=V1, y=0, yend=V2), data=spscorW_top10, arrow=arrow(length = unit(0.1, "cm"), type = "closed"))+
  geom_point(size = 2, aes(colour = trt_class))+ 
  ggrepel::geom_text_repel(
    data = spscorW_top10,
    aes(V1, V2, label = tax_label),
    size = 6,
    max.overlaps = Inf,
    box.padding = 0.3,
    point.padding = 0.2,
    segment.color = NA)  +
  scale_colour_manual(
    values = pcoa_cols2,
    breaks = names(class_labels),
    labels = class_labels) + 
  scale_fill_manual(
    values = pcoa_cols2,
    breaks = names(class_labels),
    labels = class_labels) + 
  scale_linetype_manual(
    values = c(
      "control_LIA" = "dashed",
      "latrine_LIA" = "blank",
      "control_LIA-1931" = "dashed",
      "latrine_LIA-1931" = "blank",
      "control_1931-1962" = "dashed",
      "latrine_1931-1962" = "blank",
      "control_1984-2024" = "dashed",
      "latrine_1984-2024" = "blank"
    )
  ) +
  xlab(paste0("PCoA 1 (", var_exp[1], "%)")) +
  ylab(paste0("PCoA 2 (", var_exp[2], "%)")) + 
  labs(tag = '(a)', color = NULL, title = "a) 16S Beta Diversity") +
  theme_bw() +
  theme(
    panel.border = element_blank(),
    axis.line = element_line(colour = "black") , 
    plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold",color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm") ,
    legend.position = "right",
    legend.text = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 15, face = "bold"),
    legend.key.width = unit(0.4, "cm"),
    legend.key.height = unit(0.7, "cm"),
    legend.spacing.y = unit(0.5, "cm"),
    legend.box.spacing = unit(1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5),
    legend.key = element_rect(
      colour = "black",
      fill = "white" )) +
  guides(
    colour = guide_legend(
      override.aes = list(size = 4.5, alpha = 1)
    ),
    fill = "none"
  ) + 
  theme(
    plot.tag = element_text(face = "bold", size = 18),
    plot.tag.position = c(0.02, 0.98)) 
wetbeta_chrono #1200 x 600

# Export figure taxa to BLAST

# Read representative sequences
rep_seqs <- read_qza("Jan25_rep-seqs.qza")$data

seq_df <- data.frame(
  SequenceID = names(rep_seqs),
  Sequence = as.character(rep_seqs),
  stringsAsFactors = FALSE
)

# Map wet ASV labels to original hash IDs
asv_mapping <- data.frame(
  ASV = taxa_names(filt_rare_wet2),
  SequenceID = taxa_names(filt_rare_phy_16s),
  stringsAsFactors = FALSE
)

# Extract taxonomy
tax_df <- as.data.frame(tax_table(filt_rare_wet2)) %>%
  tibble::rownames_to_column("ASV")

# Extract PCoA axis scores for each ASV
axis_df <- spscorW %>%
  dplyr::select(ASV, axis01 = V1, axis02 = V2)

# Join SIMPER results, taxonomy, mapping, sequences, and PCoA scores
chronoW_top10_blast_16s <- simper_chronoW_top10 %>%
  dplyr::left_join(tax_df, by = "ASV") %>%
  dplyr::left_join(asv_mapping, by = "ASV") %>%
  dplyr::left_join(seq_df, by = "SequenceID") %>%
  dplyr::left_join(axis_df, by = "ASV")

# 7. Export
write.csv(
  chronoW_top10_blast_16s,
  "chronoW_top10_blast_16s_TOP10_OVERALL.csv"
)

##### just LIA----
#get just lia phyloseq and metadata
filt_lia2<- subset_samples(filt_rare_wet2, soilAge %in% ('lia'))
metalia2<- metadata_wet2 %>% 
  filter(soilAge=='lia')
#get asv table and transpose it
asvLIA<- as.data.frame(otu_table(filt_lia2))
tasvLIA <- data.frame(t(asvLIA), check.names = F)

#calculate the pcoa
pcoaLIA<-cmdscale(d=distance(filt_lia2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorLIA<-as.data.frame(wascores(x = pcoaLIA$points, w = tasvLIA))

#add scores to metadata
metalia2$axis01<- vegan::scores(pcoaLIA)[,1]
metalia2$axis02<- vegan::scores(pcoaLIA)[,2]

#retrieve just the top 10 Simper ASVs coordiantes
simpscor<- spscorLIA[simpLIA_asv,]

#order the taxa to match the coordiantes
simperLIA_taxa<-simperLIA_taxa[row.names(simpscor),]

# make a list that contains the lowest taxanomic assignment for each of the top 10
simpLIA_plottaxa<- c('Solirubrobacteraceae','Xanthobacteraceae','Sphingomonadaceae','Pedobacter','Conexibacter','Micrococcaceae','Iamia','Solirubrobacteraceae')


#make hulls
find_hull <- function(df) df[chull(df$axis01, df$axis02),]
micro.hullsLIA <- ddply(metalia2, "treatment", find_hull)

#plot it
PCoALIA<-ggplot(metalia2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsLIA, 
               aes(colour = treatment, fill = treatment), alpha = 0.1, show.legend = F) +
  geom_point(size = 3, aes(color=treatment), alpha=.5) +
  geom_segment(data=simpscor, aes(x=0, xend=V1, y=0, yend=V2), arrow=arrow(length=unit(.3, units='cm')), alpha=.8, linewidth=.2)+
  geom_point(data=simpscor, aes(x=V1, y=V2), shape=3, size=2)+
  annotate(geom="text", x=simpscor$V1, y=simpscor$V2, label=simpLIA_plottaxa,
           color="black") +
  scale_color_manual(labels=c('Control', 'Latrine'), values=c('cyan3','purple3'))+
  scale_fill_manual(values=c('cyan3','purple3'))+
  xlab("PCoA 1") +
  ylab("PCoA 2") +
  labs(colour = "Treatment", title='LIA', subtitle='with top 5 Simper') +
  theme_bw() +
  theme
PCoALIA
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = PCoALIA)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\PCoALIA8.pptx")



##### just RGM wet----
filt_wet_rgm2<- subset_samples(filt_rare_wet2, soilAge %in% ('rgm'))
metargmW2<- metadata_wet2 %>% 
  filter(soilAge=='rgm')


asvWrgm<- as.data.frame(otu_table(filt_wet_rgm2))
tasvWrgm <- data.frame(t(asvWrgm), check.names = F)

#calculate the pcoa
pcoaWrgm<-cmdscale(d=distance(filt_wet_rgm2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorWrgm<-as.data.frame(wascores(x = pcoaWrgm$points, w = tasvWrgm))

simpscorWrgm<- spscorWrgm[simpWrgm_asv,]

#order the taxa to match the coordiantes
simperWrgm_taxa<-simperWrgm_taxa[row.names(simpscorWrgm),]

# make a list that contains the lowest taxanomic assignment for each of the top 10
simpWrgm_plottaxa<- c('Chitinophagaceae','Solirubrobacteraceae','Tychonema_CCAP_1459-11B','Acidimicrobiaceae','Micrococcaceae','Spirosoma','Sphingomonadaceae','Planococcaceae')
#,,,'Solirubrobacteraceae','Tychonema_CCAP_1459-11B')


#add the scores to the metadata
metargmW2$axis01<- vegan::scores(pcoaWrgm)[,1]
metargmW2$axis02<- vegan::scores(pcoaWrgm)[,2]
find_hull <- function(df) df[chull(df$axis01, df$axis02),]
micro.hullsRGMW<- ddply(metargmW2, "treatment", find_hull)


PCoARGMw<-ggplot(metargmW2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsRGMW, 
               aes(colour = treatment, fill = treatment), alpha = 0.1, show.legend = F) +
  geom_segment(data=simpscorWrgm, aes(x=0, xend=V1, y=0, yend=V2), arrow=arrow(length=unit(.3, units='cm')), alpha=.8, linewidth=.2)+
  geom_point(size = 3,alpha=.5, aes(color=treatment)) +
  geom_point(data=simpscorWrgm, aes(x=V1, y=V2), shape=3, size=2)+
  annotate(geom="text", x=simpscorWrgm$V1, y=simpscorWrgm$V2, label=simpWrgm_plottaxa,
           color="black") +
  scale_color_manual(labels=c('Control', 'Latrine'), values=c('cyan3','purple3'))+
  scale_fill_manual(values=c('cyan3','purple3'))+
  xlab("PCoA 1") +
  ylab("PCoA 2") +
  labs(colour = "Treatment", title='RGM Wet', subtitle='top 5 Simper') +
  theme_bw() +
  theme
PCoARGMw


#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = PCoARGMw)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\PCoARGMw8.pptx")



###### rgm dry----
filt_dryRGM2<- subset_samples(filt_rare_RGM2, `month.collected` %in% ('dry'))
metaDryRGM2<- metadata_RGM2 %>% 
  filter(`month-collected`=='dry') 

asvDrgm<- as.data.frame(otu_table(filt_dryRGM2))
tasvDrgm <- data.frame(t(asvDrgm), check.names = F)

#calculate the pcoa
pcoaDrgm<-cmdscale(d=distance(filt_dryRGM2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorDrgm<-as.data.frame(wascores(x = pcoaDrgm$points, w = tasvDrgm))
simpscorDrgm<- spscorDrgm[simpDrgm_asv,]

#order the taxa to match the coordiantes
simperDrgm_taxa<-simperDrgm_taxa[row.names(simpscorDrgm),]

# make a list that contains the lowest taxanomic assignment for each of the top 10
simpDrgm_plottaxa<- c('Solirubrobacteraceae','Chitinophagaceae','Solirubrobacteraceae','Acidimicrobiaceae','Solirubrobacteraceae','Paenarthrobacter','Sphingomonadaceae','Micrococcaceae')
                      #,'Hassallia','Xanthobacteraceae')

metaDryRGM2$axis01<- vegan::scores(pcoaDrgm)[,1]
metaDryRGM2$axis02<- vegan::scores(pcoaDrgm)[,2]

find_hull <- function(df) df[chull(df$axis01, df$axis02),]
micro.hullsRGMD<- ddply(metaDryRGM2, "treatment", find_hull)


PCoArgmD<-ggplot(metaDryRGM2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsRGMD, 
               aes(colour = treatment, fill = treatment), alpha = 0.1, show.legend = F) +
  geom_point(size = 3, alpha=.5, aes(color=treatment)) +
  #geom_point(data=simpscorDrgm, aes(x=V1, y=V2), shape=3, size=2)+
  #geom_segment(data=simpscorDrgm, aes(x=0, xend=V1, y=0, yend=V2), arrow=arrow(length=unit(.3, units='cm')), alpha=.8, linewidth=.2)+
  #annotate(geom="text", x=simpscorDrgm$V1, y=simpscorDrgm$V2, label=simpDrgm_plottaxa,
  #         color="black") +
  scale_color_manual(labels=c('Control', 'Latrine'), values=c('cyan3','purple3'))+
  scale_fill_manual(values=c('cyan3','purple3'))+
  xlab("PCoA 1") +
  ylab("PCoA 2") +
  labs(colour = "Treatment", title='RGM Dry', subtitle='') +
  theme_bw() +
  theme
PCoArgmD
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = PCoArgmD)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\PCoArgmD8.pptx")



##### all RGM----
asvrgm<- as.data.frame(otu_table(filt_rare_RGM2))
tasvrgm <- data.frame(t(asvrgm), check.names = F)

#calculate the pcoa
pcoargm<-cmdscale(d=distance(filt_rare_RGM2, method='wunifrac'), eig=T)

#retrieve species scores for it
spscorrgm<-as.data.frame(wascores(x = pcoargm$points, w = tasvrgm))

metadata_RGM2$axis01<- vegan::scores(pcoargm)[,1]
metadata_RGM2$axis02<- vegan::scores(pcoargm)[,2]

micro.hullsR <- ddply(metadata_RGM2, "trt_month", find_hull)

ggplot(metadata_RGM2, aes(axis01, axis02)) +
  geom_polygon(data = micro.hullsR, 
               aes(colour = trt_month, fill = trt_soilAge), alpha = 0.1, show.legend = F) +
  geom_point(size = 4, aes(color=trt_month)) +
  #geom_segment(aes(x=0, y=0, xend=V1, yend=V2), data=spscorrgm, arrow=arrow())+
  scale_color_discrete(labels=c('Dry Control', 'Wet Control', 'Dry Latrine', 'Wet Latrine'))+
  xlab("PCoA 1") +
  ylab("PCoA 2") +
  labs(colour = "Treatment", title='by Season') +
  theme_bw() +
  theme







# Dendrogram and Heat maps----


############# dendrogram----

#lia dendrogram----
# get the distance matrix
distlia<- distance(filt_lia2, method='wunifrac')
# make a dendrogram using hclust on the distance
dendLia<- as.dendrogram(hclust(distlia, method='ward.D2'))
#color the branches so at the first split, one split is one color and the other split is the other
dendLia<- color_branches(dendLia, k=2, col=c("cyan3","purple3"))
col_labels<- get_leaves_branches_col(dendLia)
col_labels <- col_labels[order(order.dendrogram(dendLia))]
dendLia <- set(dendLia, "labels_cex", 0.8)
dendLia<-place_labels(dendLia, as.character(metalia2$latrine_trt))
#this sets the dimensions of the plotting plane so that the dendrogram fits in it
par(mar = c(1,1,1,14))
plot_horiz.dendrogram(dendLia, side=F)

#get the lables in order for use in the heat map
LIAlab<-labels(dendLia)


######### rgm wet dendrogram----
distrgmW<- distance(filt_wet_rgm2, method='wunifrac')
dendrgmW<- as.dendrogram(hclust(distrgmW, method='ward.D2'))
dendrgmW<- color_branches(dendrgmW, k=2, col=c("cyan3","purple3"))
col_labels<- get_leaves_branches_col(dendrgmW)
col_labels <- col_labels[order(order.dendrogram(dendrgmW))]
dendrgmW <- set(dendrgmW, "labels_cex", 0.8)
dendrgmW<-place_labels(dendrgmW, as.character(metargmW2$latrine_trt))
par(mar = c(1,1,1,14))
plot_horiz.dendrogram(dendrgmW, side=F)

rgmWlab<-labels(dendrgmW)

#####rgm dry dendrogram----
distrgmD<- distance(filt_dryRGM2, method='wunifrac')
dendrgmD<- as.dendrogram(hclust(distrgmD, method='ward.D2'))
dendrgmD<- color_branches(dendrgmD, k=2, col=c("cyan3","purple3"))
col_labels<- get_leaves_branches_col(dendrgmD)
col_labels <- col_labels[order(order.dendrogram(dendrgmD))]
dendrgmD <- set(dendrgmD, "labels_cex", 0.8)
dendrgmD<-place_labels(dendrgmD, as.character(metaDryRGM2$latrine_trt))
par(mar = c(1,1,1,14))
plot_horiz.dendrogram(dendrgmD, side=F)

rgmDlab<-labels(dendrgmD)



### plot ts heatmap code----
#I had to change the code because the mutate_() function doesn't work anymore and R will
#no longer ignore it and then it wasn't working so I had to remove a ~ that they had inthe code
#but basically I had to manually make this function instead of using the mctoolsr one to make the heatmaps
plot_ts_heatmap = function(tax_table, metadata_map, min_rel_abund, type_header,
                           scale_by = 'all', custom_sample_order,
                           rev_taxa = FALSE, custom_taxa_order, other_label,
                           remove_other = FALSE,
                           colors = c('blue', 'white', 'red')) {
  # group all taxa lower than threshold into other
  lt_thresh = tax_table[rowMeans(tax_table) < min_rel_abund,]
  gt_thresh = tax_table[rowMeans(tax_table) >= min_rel_abund,]
  Other = colSums(lt_thresh)
  sumtax_mod = rbind(gt_thresh, Other = Other)
  # remove other
  if (remove_other) {
    sumtax_mod = sumtax_mod[row.names(sumtax_mod) != 'Other',]
  }
  if (!missing(other_label)) {
    row.names(sumtax_mod)[row.names(sumtax_mod) == 'Other'] = other_label
  }
  # get means
  sumtax_smry = taxa_summary_by_sample_type(sumtax_mod, metadata_map,
                                            type_header, smry_fun = mean)
  sumtax_smry = round(sumtax_smry * 100, 1)
  melted = reshape2::melt(sumtax_smry)
  if (scale_by == 'sample_types') {
    to_plot = dplyr::mutate(dplyr::group_by(melted, "Var2"),
                             scaled =  scales::rescale(value))
  } else if (scale_by == 'taxa') {
    to_plot = dplyr::mutate(dplyr::group_by(melted, "Var1"),
                             scaled =  scales::rescale(value))
  } else if (scale_by == 'all') {
    to_plot = dplyr::mutate(melted, scaled =  scales::rescale(value))
  } else
    stop("scale_by must be one of: 'sample_types', 'taxa' or 'all'.")
  if (!missing(custom_sample_order)) {
    to_plot$Var2 = factor(to_plot$Var2, levels = rev(custom_sample_order))
  }
  if (!missing(custom_taxa_order)) {
    to_plot$Var1 = factor(to_plot$Var1, levels = custom_taxa_order)
  }
  # reverse order of taxa
  if (rev_taxa) {
    to_plot$Var1 = factor(to_plot$Var1, levels = rev(unique(to_plot$Var1)))
  }
  # plot
  # https://learnr.wordpress.com/2010/01/26/ggplot2-quick-heatmap-plotting/
  p = ggplot2::ggplot(to_plot, ggplot2::aes_string("Var1", "Var2", 
                                                   fill = "scaled")) +
    ggplot2::geom_tile(color = 'black', size = 0.25) +
    ggplot2::scale_fill_gradientn(colours = colors,
                                  values = c(
                                    min(to_plot$scaled),
                                    mean(to_plot$scaled),
                                    max(to_plot$scaled)
                                  )) +
    ggplot2::xlab('') + ggplot2::ylab('') +
    ggplot2::theme(
      legend.position = 'none',
      axis.ticks = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(
        angle = 90,
        hjust = 1, vjust = 0.25
      ),
      axis.text = ggplot2::element_text(color = 'gray20')
    ) +
    ggplot2::geom_text(data = to_plot, ggplot2::aes_string(label = "value"), 
                       size = 3) +
    ggplot2::scale_x_discrete(expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = c(0, 0))
  p
}

#' @title Collapse taxonomy dataframe to character vector
#' @description A quick way to get taxonomy strings for each taxon
#' @param taxonomy_df The dataframe containing taxonomy as loaded by
#'   \code{\link{load_taxa_table}}.
#' @concept Taxonomy-based analyses
#' @examples 
#' collapse_taxonomy(fruits_veggies$taxonomy_loaded)
collapse_taxonomy = function(taxonomy_df) {
  apply(taxonomy_df, 1, function(x)
    paste0(x, collapse = '; '))
}

###############heatmap----

#########lia----
#glomerate by phylum
glomL <- tax_glom(filt_lia2, taxrank = 'Phylum')
#melt it
datL <- psmelt(glomL)
#make it a character
datL$Phylum <- as.character(datL$Phylum)

#aggregate each phylum for each sample
Phylum_abundanceL <- aggregate(Abundance~Sample+Phylum, datL, FUN=sum)
#cast it so it is long i think?
Phylum_abundanceL <- cast(Phylum_abundanceL, Sample ~ Phylum)

#change row names to match sample
row.names(Phylum_abundanceL)<- Phylum_abundanceL$Sample

#de-select first column
Phylum_abundanceL<- Phylum_abundanceL[,2:44]
#make it a data frame bc right now it's a cast df bc we used the cast function
Phylum_abundanceL<- as.data.frame(Phylum_abundanceL)


#calculate relative abundance
Phy_relabL<-make_relative(as.matrix(Phylum_abundanceL))
Phy_relabL<-data.frame(Phy_relabL, check.names=F)
#transpose it
Phy_relabLt<- data.frame((t(Phy_relabL)), check.names=F)

#order labels to match dendrogram by making it a factor
metalia2$latrine_trt<- factor(metalia2$latrine_trt, levels=LIAlab)

#plot it

dev.off()
heatlia<-plot_ts_heatmap(Phy_relabLt, metalia2, 0.01, "latrine_trt", colors=c('#fcfdbf','#b73779', '#403c3c')) +
  theme(axis.text.y = element_text(size = 12, hjust = 0,
                                   margin = margin(c(0,-1,0,0))),
        axis.text.x = element_text(size = 10, angle = 30, hjust = 1, vjust = 1,
                                   margin = margin(c(-1.5,0,0,0))),
        plot.margin = unit(c(0.1,0.1,0.1,1), "cm"))+
  labs(title='LIA')
heatlia
#the colors part in the first line of the heatmap sets the gradient for the tile colors.
# you can set up to three

#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = heatlia)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\heatlia2.pptx") #specify file path. powerpoint should not be made already, this makes it for you


########for wet rgm----
#aggregate the taxa at the phylum level
glomW <- tax_glom(filt_wet_rgm2, taxrank = 'Phylum')
datW <- psmelt(glomW)
datW$Phylum <- as.character(datW$Phylum)

Phylum_abundanceW <- aggregate(Abundance~Sample+Phylum, datW, FUN=sum)
Phylum_abundanceW <- cast(Phylum_abundanceW, Sample ~ Phylum)

row.names(Phylum_abundanceW)<- Phylum_abundanceW$Sample
Phylum_abundanceW<- Phylum_abundanceW[,2:44]
Phylum_abundanceW<- as.data.frame(Phylum_abundanceW)


#calculate relative abundance
Phy_relabW<-make_relative(as.matrix(Phylum_abundanceW))
Phy_relabW<-data.frame(Phy_relabW, check.names=F)
#transpose it
Phy_relabWt<- data.frame((t(Phy_relabW)), check.names=F)

metargmW2<- metadata_wet2 %>% 
  filter(soilAge=='rgm')

#order latrine names
metargmW2$latrine_trt<- factor(metargmW2$latrine_trt, levels=rgmWlab)


#plot it
heatrgmw<-plot_ts_heatmap(Phy_relabWt, metargmW2, 0.01, "latrine_trt", colors=c('#fcfdbf','#b73779', '#403c3c')) +
  theme(axis.text.y = element_text(size = 10, hjust = 0,
                                    margin = margin(c(0,-1,0,0))),
        axis.text.x = element_text(size = 10, angle = 30, hjust = 1, vjust = 1,
                                   margin = margin(c(-1.5,0,0,0))),
        plot.margin = unit(c(0.1,0.1,0.1,1), "cm"))+
  labs(title='Wet RGM')
heatrgmw
#export the plot to a powerpoint to edit
fig_dml<- rvg::dml(ggobj = heatrgmw)

officer::read_pptx() %>%
  # add slide 
  officer::add_slide() %>%
  # specify object and location of object 
  officer::ph_with(fig_dml, ph_location()) %>%
  # export slide 
  base::print(
    target = "F:\\Research\\16S_Soil\\Plots\\heatrgmw3.pptx") #specify file path. powerpoint should not be made already, this makes it for you


### for dry rgm----
#glomerate it 

glomR <- tax_glom(filt_dryRGM2, taxrank = 'Phylum') 
datR <- psmelt(glomR) 
datR$Phylum <- as.character(datR$Phylum)

Phylum_abundanceR <- aggregate(Abundance~Sample+Phylum, datR, FUN=sum)
Phylum_abundanceR <- cast(Phylum_abundanceR, Sample ~ Phylum)

row.names(Phylum_abundanceR)<- Phylum_abundanceR$Sample
Phylum_abundanceR<- Phylum_abundanceR[,2:44]
Phylum_abundanceR<- as.data.frame(Phylum_abundanceR)


#calculate relative abundance
Phy_relabR<-make_relative(as.matrix(Phylum_abundanceR)) #this is relative abundace out of all ASVs in that sample (3705)
Phy_relabR<-data.frame(Phy_relabR, check.names=F)
#transpose it
Phy_relabRt<- data.frame((t(Phy_relabR)), check.names=F)

metaDryRGM2<- metadata_RGM2 %>% 
  filter(`month-collected`=='dry') 
  


metaDryRGM2$latrine_trt<- factor(metaDryRGM2$latrine_trt, levels=rgmDlab)


#plot it
plot_ts_heatmap(Phy_relabRt, metaDryRGM2, 0.01, "latrine_trt", colors=c('#fcfdbf','#b73779', '#403c3c')) +
  theme(axis.text.y = element_text(size = 12, hjust = 0,
                                   margin = margin(c(0,-1,0,0))),
        axis.text.x = element_text(size = 10, angle = 30, hjust = 1, vjust = 1,
                                   margin = margin(c(-1.5,0,0,0))),
        plot.margin = unit(c(0.1,0.1,0.1,1), "cm")) +
  labs(title='RGM Dry')












### stacked bar plot----




##By sample 

#make taxa a row
Phy_relabLt$taxa<- row.names(Phy_relabLt)
Phy_relabWt$taxa<- row.names(Phy_relabWt)
Phy_relabRt$taxa<- row.names(Phy_relabRt)
#set global color scheme with unique, consistent colors for taxa 
all_taxa <- sort(unique(c(
  Phy_relabLt$taxa,  
  Phy_relabWt$taxa, 
  Phy_relabRt$taxa)))
cols <- setNames(colorRampPalette(brewer.pal(12, "Paired"))(length(all_taxa)), all_taxa)

#original cols 
base_cols <- c("#87CEEBFF", "#32CD32FF", "#BA55D3FF", "#F08080FF", "#4682B4FF", "#9ACD32FF", "#40E0D0FF", "#FF69B4FF", "#F0E68CFF", "#D2B48CFF", "#8FBC8BFF", "#6495EDFF", "#DDA0DDFF", "#5F9EA0FF", "#FFDAB9FF", "#FFA07AFF")

cols <- setNames(colorRampPalette(base_cols)(length(all_taxa)), all_taxa)

# higher contrast colors
cols <- c("#93CAE0", "#55D45B", "#CE88E1", "violetred", "darkorange", "#ADcc5B", "#FC93C9", "#8CBBBC", "tomato", "#93B4F2", "springgreen2", "#DFB5E9", "#40E0D0FF", "#D6C0AA", "#87CEEBFF", "#FA555B", "#9C60FF", "#F0E68CFF", "#FE4CEB", "#5F9EA0FF", "#8C67A1","#F9935B", "#9E4C55", "#734CCf", "#B55BA3", "#558167", "#DA60FF", "#7CA4CB", "dodgerblue1", "#717988", "#E5BD4C", "#C7BDC7", "#FEA1ED","#4CA855","#BBA0FC", "#4C99F8", "#FF55CF", "#D0B9F7", "deeppink3", "chartreuse3", "#60D2AA", "#ffeb3b", "#EB5B91")
               

cols <- setNames(
  c("#93CAE0", "#55D45B", "#CE88E1", "violetred", "darkorange",
    "#ADcc5B", "#FC93C9", "#8CBBBC", "tomato", "#93B4F2",
    "springgreen2", "#DFB5E9", "#40E0D0FF", "#D6C0AA",
    "#87CEEBFF", "#FA555B", "#9C60FF", "#F0E68CFF",
    "#FE4CEB", "#5F9EA0FF", "#8C67A1", "#F9935B",
    "#9E4C55", "#734CCf", "#B55BA3", "#558167",
    "#DA60FF", "#7CA4CB", "dodgerblue1", "#717988",
    "#E5BD4C", "#C7BDC7", "#FEA1ED", "#4CA855",
    "#BBA0FC", "#4C99F8", "#FF55CF", "#D0B9F7",
    "deeppink3", "chartreuse3", "#60D2AA", "#ffeb3b",
    "#EB5B91"),
  all_taxa
)


#option 3 
cols_raw <- Polychrome::createPalette(
  43,
  c("#87CEEBFF", "#32CD32FF", "#BA55D3FF", "#F08080FF",
    "#4682B4FF", "#9ACD32FF", "#40E0D0FF", "#FF69B4FF",
    "#F0E68CFF", "#D2B48CFF", "#8FBC8BFF", "#6495EDFF",
    "#DDA0DDFF", "#5F9EA0FF", "#FFDAB9FF", "#FFA07AFF", 
    ),
  range = c(20, 70)
)

pastelize <- function(cols, amount = 0.20) {
  rgb_mat <- grDevices::col2rgb(cols)
  
  pastel_mat <- rgb_mat + (255 - rgb_mat) * amount
  
  grDevices::rgb(
    pastel_mat[1, ],
    pastel_mat[2, ],
    pastel_mat[3, ],
    maxColorValue = 255
  )
}

# Apply pastel effect
cols <- setNames(
  pastelize(cols_raw, amount = 0.30),
  all_taxa
)


#list of taxa that were significant for differential abundance 
sigphyla_wet_ref <- c("Abditibacteriota", "Armatimonadota", "Deinococcota", "Gemmatimonadota", "Nitrospirota") 
sigphyla_wet_lat <- c("Thermodesulfobacteriota" , "Bacillota", "Fibrobacterota")
sigphyla_dry_lat <- c("Fibrobacterota", "Bacillota")


#LIA using phylum

#make long format & join metadata 
Phy_relabLtlong<- pivot_longer(Phy_relabLt, names_to='sample', cols=1:8)
Phy_relabLtlong <- Phy_relabLtlong %>%
  left_join(metalia2 %>% select(SampleID, treatment, latrine),
            by = c("sample" = "SampleID"))
Phy_relabLtlong$latrine <- gsub("^L", "", Phy_relabLtlong$latrine) #remove L for labelling
# order samples for plotting 
sample_order <- Phy_relabLtlong %>%
  arrange(treatment, sample) %>%
  pull(sample) %>%
  unique()
Phy_relabLtlong$sample <- factor(
  Phy_relabLtlong$sample,
  levels = sample_order)

#format sample names 
sample_labels <- Phy_relabLtlong %>%
  distinct(sample, latrine) %>%
  arrange(sample)

label_vec <- setNames(
  sample_labels$latrine,
  sample_labels$sample)

#plot 1275 x 680
ggplot(Phy_relabLtlong,
       aes(x = sample, y = value, fill = taxa)) +
  geom_bar(stat = "identity", position = "fill") +
  facet_grid(~treatment,
             scales = "free_x",
             space = "free_x", 
             labeller = labeller(
               treatment = c(
                 control = "Reference",
                 latrine = "Latrine" ))) +
  scale_x_discrete(labels = label_vec) +
  labs(x = "Site", y = "Relative abundance", fill = "Phylum", tag = "(a)") +
  scale_fill_manual(values = cols) +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))  +
  ggtitle("16S") + 
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.x = element_text(size = 16),
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold",color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm") ,
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "right",
    legend.text = element_text(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  guides(fill = guide_legend(
    ncol = 1,          
    byrow = TRUE)) + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 






#RGM Wet

#make long format & join metadata 
Phy_relabWtlong<- pivot_longer(Phy_relabWt, names_to='sample', cols=1:38)
Phy_relabWtlong <- Phy_relabWtlong %>%
  left_join(metargmW2 %>% select(SampleID, treatment, latrine),
            by = c("sample" = "SampleID"))
Phy_relabWtlong$latrine <- gsub("^L", "", Phy_relabWtlong$latrine) #remove L for labelling
# order samples for plotting 
sample_order <- Phy_relabWtlong %>%
  arrange(treatment, sample) %>%
  pull(sample) %>%
  unique()
Phy_relabWtlong$sample <- factor(
  Phy_relabWtlong$sample,
  levels = sample_order)

#format sample names 
sample_labels <- Phy_relabWtlong %>%
  distinct(sample, latrine) %>%
  arrange(sample)
label_vec <- setNames(
  sample_labels$latrine,
  sample_labels$sample)

#significant phyla 
Phy_relabWtlong$Phylum_lab <- Phy_relabWtlong$taxa
Phy_relabWtlong$Phylum_lab <- ifelse(
  Phy_relabWtlong$taxa %in% c(sigphyla_wet_ref, sigphyla_wet_lat),
  paste0("**", Phy_relabWtlong$Phylum_lab, "**"),
  Phy_relabWtlong$Phylum_lab)
sig <- c(sigphyla_wet_ref, sigphyla_wet_lat)

#plot 1275 x 680
ggplot(Phy_relabWtlong, 
       aes(x = sample, y = value, fill = taxa)) +
  geom_bar(stat = "identity", position = "fill") +
  facet_grid(~treatment,
             scales = "free_x",
             space = "free_x", 
             labeller = labeller(
               treatment = c(
                 control = "Reference",
                 latrine = "Latrine" ))) +
  scale_x_discrete(labels = label_vec) +
  labs(x = "Site", y = "Relative abundance", fill = "Phylum", tag = "(a)") +
  #scale_fill_manual(values = cols) +
  scale_fill_manual(
    values = cols,
    drop = FALSE,
    labels = function(x) {
      ifelse(
        x %in% sigphyla_wet_ref,
        paste0("**", x, "** −"),
        ifelse(
          x %in% sigphyla_wet_lat,
          paste0("**", x, "** +"),
          x) ) }) + 
  theme(legend.text = element_markdown(size = 14, face = "bold"))+
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  theme_bw() +
  ggtitle("16S") + 
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm"),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "right",
    legend.text = ggtext::element_markdown(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  guides(fill = guide_legend(
    ncol = 1,          
    byrow = TRUE)) + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 

  



#RGM dry

Phy_relabRtlong<- pivot_longer(Phy_relabRt, names_to='sample', cols=1:24)
Phy_relabRtlong <- Phy_relabRtlong %>%
  left_join(metaDryRGM2 %>% select(SampleID, treatment, latrine),
            by = c("sample" = "SampleID"))
Phy_relabRtlong$latrine <- gsub("^L", "", Phy_relabRtlong$latrine) #remove L for labelling
# order samples for plotting 
sample_order <- Phy_relabRtlong %>%
  arrange(treatment, sample) %>%
  pull(sample) %>%
  unique()
Phy_relabRtlong$sample <- factor(
  Phy_relabRtlong$sample,
  levels = sample_order)


#format sample names 
sample_labels <- Phy_relabRtlong %>%
  distinct(sample, latrine) %>%
  arrange(sample)
label_vec <- setNames(
  sample_labels$latrine,
  sample_labels$sample)

#significant phyla 
Phy_relabRtlong$Phylum_lab <- Phy_relabRtlong$taxa
Phy_relabRtlong$Phylum_lab <- ifelse(
  Phy_relabRtlong$taxa %in% c(sigphyla_dry_lat),
  paste0("**", Phy_relabRtlong$Phylum_lab, "**"),
  Phy_relabRtlong$Phylum_lab)
sig <- c(sigphyla_dry_lat)


#plot 1275 x 680
ggplot(Phy_relabRtlong, 
       aes(x = sample, y = value, fill = taxa)) +
  geom_bar(stat = "identity", position = "fill") +
  facet_grid(~treatment,
             scales = "free_x",
             space = "free_x", 
             labeller = labeller(
               treatment = c(
                 control = "Reference",
                 latrine = "Latrine" ))) +
  scale_x_discrete(labels = label_vec) +
  labs(x = "Site", y = "Relative abundance", fill = "Phylum", tag = "(a)" ) +
 # scale_fill_manual(values = cols) +
  scale_fill_manual(
    values = cols,
    drop = FALSE,
    labels = function(x) {
      ifelse(
        x %in% sigphyla_dry_lat,
        paste0("**", x, "** +"),
        x)} )+ 
  theme(legend.text = element_markdown(size = 14, face = "bold"))+
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm"),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "right",
    legend.text = ggtext::element_markdown(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  ggtitle("16S") + 
  guides(fill = guide_legend(
    ncol = 1,          
    byrow = TRUE))  + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 


#By treatment/season



###########RGM dry----
#add control/latrine data to relative abundance matrix
dry_trt<-metaDryRGM2$treatment
Phy_relabR$treatment<- dry_trt

#recode treatment to be a number
Phy_relabR$trt_num<- ifelse(Phy_relabR$treatment=='latrine', 1, 0)
Phy_relabR<- Phy_relabR %>% 
  select(-treatment)

#select just control sites and average the Phyla relative abundances
dryC_avgab<-Phy_relabR %>% 
  filter(trt_num==0) %>% 
  colMeans() 

dryC_avgab<- data.frame(dryC_avgab*100) #multiplying *100 gives percent
dryC_avgab <- dryC_avgab[1:43,, drop=F]

#select just latrine sites and average the Phyla relative abundances
dryL_avgab<-Phy_relabR %>% 
  filter(trt_num==1) %>% 
  colMeans() 

dryL_avgab<- data.frame(dryL_avgab*100) 
dryL_avgab <- dryL_avgab[1:43,, drop=F]

#join them together
dry_avgab<- merge(dryC_avgab, dryL_avgab, by='row.names')
dry_avgab<- dry_avgab %>% 
  dplyr::rename(Phylum=Row.names, control_ab=dryC_avgab...100, latrine_ab=dryL_avgab...100)

###group things <1% separately for latrines and controls
low_dryC_Phy<-dry_avgab %>% 
  filter(control_ab<1) %>% 
  select(Phylum)

low_dryL_Phy<-dry_avgab %>% 
  filter(latrine_ab<1) %>% 
  select(Phylum)

#make a variable so anything <1% is a 1 and all other phyla have a unique number
#but do it separately for latrines and controls. so the Other category is anything not identified
# and anything <1% in that specific treatment
dry_avgab$phyC<- ifelse(dry_avgab$Phylum %in% low_dryC_Phy$Phylum, 1, ifelse(dry_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))
dry_avgab$phyL<- ifelse(dry_avgab$Phylum %in% low_dryL_Phy$Phylum, 1, ifelse(dry_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))

#combine the other data and filter out the things
dry_final_ab<-dry_avgab %>% 
  group_by(phyC) %>% #group by unique phyla or other for controls
  mutate(control_ab_pro=sum(control_ab)) %>% #sum abundances for others and incertae sedis
  print(n=43) %>% 
  ungroup() %>% 
  group_by(phyL) %>% #group by unique phyla for latrines
  mutate(latrine_ab_pro=sum(latrine_ab)) %>%  #sum abundances for others and incertae sedis
  ungroup() %>% 
  filter((phyC>1 | phyL>1) | Phylum=='Abditibacteriota') %>% #filter out all the things that were grouped except for 1
  select(c('control_ab_pro','latrine_ab_pro','Phylum')) %>%  #select the relevant columns
  pivot_longer(cols=1:2, names_to='treatment', values_to='avg_rel_ab') #make long format

#rename the one we kept to Other (make sure you have the right column)
dry_final_ab$Phylum[1:2]='Other'

#well it kept control and latrine for each one (for example Cyanobacteria is >1% for controls but 'other' for latrines)
#so we need to remove those remaining that are <1% for just one group
dry_final_ab<-subset(dry_final_ab,! (avg_rel_ab==avg_rel_ab[2] & Phylum != 'Other') )
dry_final_ab<-subset(dry_final_ab,! (avg_rel_ab==avg_rel_ab[1] & Phylum != 'Other') )
#make a soil type column
dry_final_ab$soil<-'dryRGM'

ggplot(dry_final_ab, aes(fill=Phylum, x=treatment, y=avg_rel_ab))+
  geom_bar(position='fill', stat='identity')


###########RGM wet----
#add control/latrine data to relative abundance matrix
wet_trt<-metargmW2$treatment #make sure samples are in the same order
Phy_relabW$treatment<- wet_trt

#recode treatment to be a number
Phy_relabW$trt_numW<- ifelse(Phy_relabW$treatment=='latrine', 1, 0)
Phy_relabW<- Phy_relabW %>% 
  select(-treatment)

#select just control sites and average the Phyla relative abundances
wetC_avgab<-Phy_relabW %>% 
  filter(trt_numW==0) %>% 
  colMeans() 

wetC_avgab<- data.frame(wetC_avgab*100) #multiplying *100 gives percent
wetC_avgab <- wetC_avgab[1:43,, drop=F]

#select just latrine sites and average the Phyla relative abundances
wetL_avgab<-Phy_relabW %>% 
  filter(trt_numW==1) %>% 
  colMeans() 

wetL_avgab<- data.frame(wetL_avgab*100) 
wetL_avgab <- wetL_avgab[1:43,, drop=F]

#join them together
wet_avgab<- merge(wetC_avgab, wetL_avgab, by='row.names')
wet_avgab<- wet_avgab %>% 
  dplyr::rename(Phylum=Row.names, control_ab=wetC_avgab...100, latrine_ab=wetL_avgab...100)

###group things <1% separately for latrines and controls
low_wetC_Phy<-wet_avgab %>% 
  filter(control_ab<1) %>% 
  select(Phylum)

low_wetL_Phy<-wet_avgab %>% 
  filter(latrine_ab<1) %>% 
  select(Phylum)

#make a variable so anything <1% is a 1 and all other phyla have a unique number
#but do it separately for latrines and controls. so the Other category is anything not identified
# and anything <1% in that specific treatment
wet_avgab$phyC<- ifelse(wet_avgab$Phylum %in% low_wetC_Phy$Phylum, 1, ifelse(wet_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))
wet_avgab$phyL<- ifelse(wet_avgab$Phylum %in% low_wetL_Phy$Phylum, 1, ifelse(wet_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))

#combine the other data and filter out the things
wet_final_ab<-wet_avgab %>% 
  group_by(phyC) %>% #group by unique phyla or other for controls
  mutate(control_ab_pro=sum(control_ab)) %>% #sum abundances for others and incertae sedis
  print(n=43) %>% 
  ungroup() %>% 
  group_by(phyL) %>% #group by unique phyla for latrines
  mutate(latrine_ab_pro=sum(latrine_ab)) %>%  #sum abundances for others and incertae sedis
  ungroup() %>% 
  filter((phyC>1 | phyL>1) | Phylum=='Armatimonadota') %>% #filter out all the things that were grouped except for 1
  select(c('control_ab_pro','latrine_ab_pro','Phylum')) %>%  #select the relevant columns
  pivot_longer(cols=1:2, names_to='treatment', values_to='avg_rel_ab') #make long format

#rename the one we kept to Other (make sure you have the right column)
wet_final_ab$Phylum[7:8]='Other'

#well it kept control and latrine for each one 
#so we need to remove those remaining that are <1% for just one group
wet_final_ab<-subset(wet_final_ab,! (avg_rel_ab==avg_rel_ab[8] & Phylum != 'Other') )
wet_final_ab<-subset(wet_final_ab,! (avg_rel_ab==avg_rel_ab[6] & Phylum != 'Other') )

#make soil type column
wet_final_ab$soil<- 'wetRGM'

ggplot(wet_final_ab, aes(fill=Phylum, x=treatment, y=avg_rel_ab))+
  geom_bar(position='fill', stat='identity')
#looks great! now to do for the other data

### LIA
#add control/latrine data to relative abundance matrix
lia_trt<-metalia2$treatment #make sure samples are in the same order
Phy_relabL$treatment<- lia_trt

#recode treatment to be a number
Phy_relabL$trt_numL<- ifelse(Phy_relabL$treatment=='latrine', 1, 0)
Phy_relabL<- Phy_relabL %>% 
  select(-treatment)

#select just control sites and average the Phyla relative abundances
liaC_avgab<-Phy_relabL %>% 
  filter(trt_numL==0) %>% 
  colMeans() 

liaC_avgab<- data.frame(liaC_avgab*100) #multiplying *100 gives percent
liaC_avgab <- liaC_avgab[1:43,, drop=F]

#select just latrine sites and average the Phyla relative abundances
liaL_avgab<-Phy_relabL %>% 
  filter(trt_numL==1) %>% 
  colMeans() 

liaL_avgab<- data.frame(liaL_avgab*100) 
liaL_avgab <- liaL_avgab[1:43,, drop=F]

#join them together
lia_avgab<- merge(liaC_avgab, liaL_avgab, by='row.names')
lia_avgab<- lia_avgab %>% 
  dplyr::rename(Phylum=Row.names, control_ab=liaC_avgab...100, latrine_ab=liaL_avgab...100)

###group things <1% separately for latrines and controls
low_liaC_Phy<-lia_avgab %>% 
  filter(control_ab<1) %>% 
  select(Phylum)

low_liaL_Phy<-lia_avgab %>% 
  filter(latrine_ab<1) %>% 
  select(Phylum)

#make a variable so anything <1% is a 1 and all other phyla have a unique number
#but do it separately for latrines and controls. so the Other category is anything not identified
# and anything <1% in that specific treatment
lia_avgab$phyC<- ifelse(lia_avgab$Phylum %in% low_liaC_Phy$Phylum, 1, ifelse(lia_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))
lia_avgab$phyL<- ifelse(lia_avgab$Phylum %in% low_liaL_Phy$Phylum, 1, ifelse(lia_avgab$Phylum=='Incertae_Sedis', 1,seq(2,345,1)))

#combine the other data and filter out the things
lia_final_ab<-lia_avgab %>% 
  group_by(phyC) %>% #group by unique phyla or other for controls
  mutate(control_ab_pro=sum(control_ab)) %>% #sum abundances for others and incertae sedis
  print(n=43) %>% 
  ungroup() %>% 
  group_by(phyL) %>% #group by unique phyla for latrines
  mutate(latrine_ab_pro=sum(latrine_ab)) %>%  #sum abundances for others and incertae sedis
  ungroup() %>% 
  filter((phyC>1 | phyL>1) | Phylum=='Armatimonadota') %>% #filter out all the things that were grouped except for 1
  select(c('control_ab_pro','latrine_ab_pro','Phylum')) %>%  #select the relevant columns
  pivot_longer(cols=1:2, names_to='treatment', values_to='avg_rel_ab') #make long format

#rename the one we kept to Other (make sure you have the right column)
lia_final_ab$Phylum[5:6]='Other'

#well it kept control and latrine for each one 
#so we need to remove those remaining that are <1% for just one group
lia_final_ab<-subset(lia_final_ab,! (avg_rel_ab==avg_rel_ab[6] & Phylum != 'Other') )
lia_final_ab<-subset(lia_final_ab,! (avg_rel_ab==avg_rel_ab[5] & Phylum != 'Other') )

lia_final_ab$soil<- 'lia'

ggplot(lia_final_ab, aes(fill=Phylum, x=treatment, y=avg_rel_ab))+
  geom_bar(position='fill', stat='identity')
#looks great! now to do for the other data


###combine all data
allrgm<- dry_final_ab
allrgm[22:47,]<- wet_final_ab
allsoil<-allrgm
allsoil[48:70,]<- lia_final_ab
allsoil$trt_soil<- paste(allsoil$treatment, allsoil$soil, sep='_')
allsoil$trt_soil<- factor(allsoil$trt_soil, levels=c('control_ab_pro_lia','latrine_ab_pro_lia','control_ab_pro_wetRGM','latrine_ab_pro_wetRGM','control_ab_pro_dryRGM','latrine_ab_pro_dryRGM'))
write.csv(allsoil, 'allsoil_taxabar.csv')
allsoil <- read.csv("allsoil_taxabar.csv")

ggplot(allsoil, aes(x=trt_soil, y=avg_rel_ab, fill=Phylum ))+
  geom_bar(stat='identity') +
  scale_fill_manual(values=c('#bd6553','#cca86a','#bab47b','#beadc7','#a68698',
                             '#c3d9c3','#97b8bf','#7a523b','#b07f15','#1d8c27',
                             '#735a94','#965148','#4b7396','#4d4846','#869187',
                             '#781038'))+
  scale_x_discrete(labels=c('Control LIA','Latrine LIA','Control Wet RGM','Latrine Wet RGM','Control Dry RGM','Latrine Dry RGM'))+
  theme(axis.text.x=element_text(angle=60, hjust=1))



##combined wet and dry season figure 

#assign 'Other' its own color 
cols["Other"] <- "grey70"

# subset combined data
wet_sub_da <- allsoil %>%
  filter(grepl("wetRGM|lia", trt_soil))
dry_sub_da <- allsoil %>%
  filter(grepl("dryRGM", trt_soil))

#format labels 
wet_sub_da$Treatment <- ifelse(
  grepl("control", wet_sub_da$trt_soil), "Reference","Latrine")
dry_sub_da$Treatment <- ifelse(
  grepl("control", dry_sub_da$trt_soil),"Reference", "Latrine")

#groups for faceting
wet_sub_da$Soil <- case_when(
  grepl("lia", wet_sub_da$trt_soil) ~ "LIA",
  grepl("wetRGM", wet_sub_da$trt_soil) ~ "RGM")

#character phylum for color matching 
wet_sub_da$Phylum <- as.character(wet_sub_da$Phylum)
dry_sub_da$Phylum <- as.character(dry_sub_da$Phylum)

#list of taxa that were significant for differential abundance 
sigphyla_wet_ref <- c("Abditibacteriota", "Armatimonadota", "Deinococcota", "Gemmatimonadota", "Nitrospirota") 
sigphyla_wet_lat <- c("Thermodesulfobacteriota" , "Bacillota")
sigphyla_dry_lat <- c("Fibrobacterota", "Bacillota")

allsoil$Phylum_lab <- allsoil$Phylum
allsoil$Phylum_lab <- ifelse(
  allsoil$Phylum %in% c(sigphyla_wet_ref, sigphyla_wet_lat, sigphyla_dry_lat),
  paste0("**", allsoil$Phylum_lab, "**"),
  allsoil$Phylum_lab)



# PLOT 1 — wet season LIA & RGM, with symbols for DA 
sig <- c(sigphyla_wet_ref, sigphyla_wet_lat)
p1 <- ggplot(wet_sub_da, aes(x = Treatment, y = avg_rel_ab, fill = Phylum)) +
  geom_bar(stat = "identity") +
  facet_wrap(~Soil) +
 # scale_fill_manual(values = cols, drop = FALSE, labels = function(x) {
 #     ifelse(x %in% sig, paste0("**", x, "** ★"), x)
  #  }) +
  scale_fill_manual(
    values = cols,
    drop = FALSE,
    labels = function(x) {
      ifelse(
        x %in% sigphyla_wet_ref,
        paste0("**", x, "** −"),
        ifelse(
          x %in% sigphyla_wet_lat,
          paste0("**", x, "** +"),
          x) ) }) + 
  guides(fill = guide_legend(label.theme = element_markdown())) + 
  labs(
    title = "Wet Season",
    x = "",
    y = "Relative Abundance") +
  theme(legend.text = element_markdown(size = 14, face = "bold"))+
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm"),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    legend.text = ggtext::element_markdown(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  guides(fill = guide_legend(
    ncol = 3,          
    byrow = TRUE))


# PLOT 2 — dry season
p2 <- ggplot(dry_sub_da, aes(x = Treatment, y = avg_rel_ab, fill = Phylum)) +
  geom_bar(stat = "identity") +
 # scale_fill_manual(values = cols, drop = FALSE, labels = function(x) {
 #   ifelse(x %in% sigphyla_dry_lat, paste0("**", x, "** ★"), x)
 # }) +
  scale_fill_manual(
    values = cols,
    drop = FALSE,
    labels = function(x) {
      ifelse(
        x %in% sigphyla_dry_lat,
        paste0("**", x, "** +"),
        x)} ) + 
  guides(fill = guide_legend(label.theme = element_markdown())) + 
  labs(
    title = "Dry Season (RGM)",
    x = "",
    y = "Relative Abundance") +
  theme(legend.text = element_markdown(size = 14, face = "bold"))+
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    axis.title.y = element_text(face="bold", size = 18), 
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 16),
    axis.title.x = element_text(size = 18, face = "bold", color = "black"),
    plot.margin = unit(c(0.1,0.1,0,0.1),"cm"),
    strip.text = element_text(face = "bold", size = 16),
    legend.position = "bottom",
    legend.text = ggtext::element_markdown(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  guides(fill = guide_legend(
    ncol = 3,          
    byrow = TRUE))

#combined plot
(p1 | p2) +
  plot_annotation(title = "(a)", theme = theme(
    plot.title = element_text(hjust = 0.5)))


#ALL in one plot, with separate matching facet for rgmD

#create shared sig label system with w/d denotation 
legend_labels <- function(x) {
  
  lab <- paste0("**", x, "**")
  
  wet_ref <- x %in% sigphyla_wet_ref
  wet_lat <- x %in% sigphyla_wet_lat
  dry_lat <- x %in% sigphyla_dry_lat
  
  lab <- ifelse(wet_ref, paste0(lab, " W−"), lab)
  lab <- ifelse(wet_lat, paste0(lab, " W+"), lab)
  lab <- ifelse(dry_lat, paste0(lab, " D+"), lab)
  
  lab
}


#add 'panel' variable to map to panels later & combine data subsets 
wet_sub_da <- wet_sub_da %>%
  mutate(panel = if_else(Soil == "LIA", "lia", "rgm"))

dry_sub_da <- dry_sub_da %>%
  mutate(
    Soil = "RGM",
    panel = "dry_RGM")

all_sub_da <- bind_rows(wet_sub_da, dry_sub_da)
all_sub_da$panel <- factor(all_sub_da$panel, levels = c("lia", "rgm", "dry_RGM"))

p_combined <- ggplot(all_sub_da,aes(x = Treatment, y = avg_rel_ab, fill = Phylum)) +
  geom_bar(stat = "identity") +
  facet_wrap(
    ~panel,
    nrow = 1,
    labeller = labeller(panel = c(
      lia = "Wet season LIA",
      rgm = "Wet season RGM",
      dry_RGM = "Dry season RGM"))) +
  labs(tag = "(a)") + 
  scale_fill_manual(values = cols, drop = FALSE, labels = legend_labels) +
  guides(fill = guide_legend(label.theme = ggtext::element_markdown(), ncol = 3, byrow = TRUE)) +
  labs( x = "", y = "Relative abundance") +
  theme_bw() +
  theme(
    strip.text = element_text(face = "bold", size = 16),
    axis.title.y = element_text(face = "bold", size = 18),
    axis.title.x = element_text(face = "bold", size = 18),
    axis.text.x = element_text(angle = 60, hjust = 1, size = 10),
    axis.text.y = element_text(size = 16),
    legend.position = "bottom",
    legend.text = ggtext::element_markdown(size = 10, face = "bold"),
    legend.title = element_text(size = 14, face = "bold"),
    legend.key.width = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.background = element_rect(
      colour = "black",
      fill = "white",
      linewidth = 0.5)) + 
  ggtitle("16s") + 
  theme(plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        plot.tag = element_text(face = "bold", size = 18),
        plot.tag.position = c(0.02, 0.99)) 
p_combined
#export 675 x 800



