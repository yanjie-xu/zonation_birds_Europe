library(tidyverse)
library(sf)
library(stars)
library(reshape)
library(dplyr)
library(raster)
library(viridis)
library(stringr)
library(ggrepel)
library(scales)
library(ggeffects)
library(biscale)

setwd('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA')
priority = raster(paste("formal.analysis2/abundance/output/all.ABF", "/rankmap.tif", sep =""))
country = st_read('EBBA2abundance/ebba2_grid50x50_v1/EU_cropped_boundary_shp/Europe.shp')
country = st_transform(country, crs(priority))

#total maps#####
png("formal.analysis2/figures2/plot_abundance_map.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/abundance/output/all.ABF", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')
#colors = c("#4d9221", "#a1d76a", "#e6f5d0", "#fde0ef","#e9a3c9",'#c51b7d')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()




png("formal.analysis2/figures2/plot_pa_map.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/presence.absence/output/all.ABF", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()


#difference map####
abund = raster("formal.analysis2/abundance/output/all.ABF/rankmap.tif")
pa = raster("formal.analysis2/presence.absence/output/all.ABF/rankmap.tif")
diff_raster = abund - pa

diff_vals = values(diff_raster)
diff_vals = diff_vals[!is.na(diff_vals)]
diff_range = max(abs(diff_vals))

# Round up to nearest 0.1 for clean scale
rounded_range = ceiling(diff_range * 10) / 10
# Define symmetric breaks centered on 0 (odd number to ensure midpoint)
breaks = seq(-rounded_range, rounded_range, length.out = 101)  # 100 intervals, 0 centered
diff_colors = colorRampPalette(c('#c51b8a', "white", '#006837'))(100)
legend_at = seq(-rounded_range, rounded_range, by = 0.2)
legend_labels = round(legend_at, 1)

png("formal.analysis2/figures2/plot_difference_map.png", width = 3600, height = 3600, res = 600)
plot(diff_raster,
     col = diff_colors,
     breaks = breaks,
     axes = FALSE,
     frame = FALSE,
     legend = TRUE,
     axis.args = list(at = legend_at, labels = legend_labels, cex.axis = 1))
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, border = "black")

dev.off()





#Maps_sensitivity analysis
png("formal.analysis2/figures2/plot_abundance_ABFunweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/abundance/output/all.ABF.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()

png("formal.analysis2/figures2/plot_abundance_CAZ2unweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/abundance/output/all.CAZ2.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()

png("formal.analysis2/figures2/plot_abundance_CAZMAXunweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/abundance/output/all.CAZMAX.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()


png("formal.analysis2/figures2/plot_presence.absence_ABFunweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/presence.absence/output/all.ABF.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()

png("formal.analysis2/figures2/plot_presence.absence_CAZ2unweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/presence.absence/output/all.CAZ2.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()

png("formal.analysis2/figures2/plot_presence.absence_CAZMAXunweighted.png", width = 3600, height = 3600, res = 600)
priority = raster(paste("formal.analysis2/presence.absence/output/all.CAZMAX.unweighted", "/rankmap.tif", sep =""))
breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')
plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
box(col = "white")
plot(country$geometry, fill = NA, add = TRUE, axes = FALSE)
dev.off()



####performance curve

# Load necessary libraries
#library(ggplot2)
#library(reshape2)


breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')


# Read the dataset
pc = read.csv('formal.analysis2/abundance/output/all.ABF.group/group_curves.csv', sep = " ")

# Calculate the mean across columns for each row
#pc$Mean = rowMeans(pc[,-1], na.rm = TRUE)

# Reshape the data to long format for ggplot
#pc_long = melt(pc, id.vars = c("rank"))
pc[pc$rank == 0.9|pc$rank == 0.69999,]

# Plot the performance curves
ggplot(pc) +
  annotate("rect", xmin = -Inf, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = colors[1], color = 'black') +
  annotate("rect", xmin = 0.5,  xmax = 0.7, ymin = -Inf, ymax = Inf, fill = colors[2], color = 'black') +
  annotate("rect", xmin = 0.7, xmax =  0.8, ymin = -Inf, ymax = Inf, fill = colors[3], color = 'black') +
  annotate("rect", xmin = 0.8, xmax = 0.9, ymin = -Inf, ymax = Inf, fill = colors[4], color = 'black') +
  annotate("rect", xmin = 0.9, xmax = 1, ymin = -Inf, ymax = Inf, fill = colors[5], color = 'black')+
    scale_fill_identity() +  
  geom_ribbon(aes(x = rank, ymin = min.2, ymax = mean.2), fill = "gray", colour = 'black', alpha = 0.5, linetype = 'dashed') +
  geom_ribbon(aes(x = rank, ymin = min.1, ymax = mean.1), fill = "gray", colour = 'black', alpha = 0.5) +
  geom_line(aes(x = rank, y = mean.2), color = "black", linetype = 'dashed') +         # Plot individual lines
  geom_line(aes(x = rank, y = mean.1), color = "black") +
  labs( x = "Conservation priority (abundance)", y = "Coverage of species distribution") +
  theme_classic() +
  theme(plot.title = element_blank(),
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14)) +
  scale_x_continuous(trans = "reverse", 
                     breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     labels = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     expand = c(0, 0))+
  scale_y_continuous(breaks = seq(0, 1, by = 0.1))
  


 ggsave('formal.analysis2/figures2/performance.abd.png',  width = 5.8, height = 5, dpi = 800)




pc = read.csv('formal.analysis2/presence.absence/output/all.ABF.group/group_curves.csv', sep = " ")
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')
pc[pc$rank == 0.9|pc$rank == 0.69999,]

ggplot(pc) +
  annotate("rect", xmin = -Inf, xmax = 0.5, ymin = -Inf, ymax = Inf, fill = colors[1], color = 'black') +
  annotate("rect", xmin = 0.5,  xmax = 0.7, ymin = -Inf, ymax = Inf, fill = colors[2], color = 'black') +
  annotate("rect", xmin = 0.7, xmax =  0.8, ymin = -Inf, ymax = Inf, fill = colors[3], color = 'black') +
  annotate("rect", xmin = 0.8, xmax = 0.9, ymin = -Inf, ymax = Inf, fill = colors[4], color = 'black') +
  annotate("rect", xmin = 0.9, xmax = 1, ymin = -Inf, ymax = Inf, fill = colors[5], color = 'black')+
  scale_fill_identity() +  
  geom_ribbon(aes(x = rank, ymin = min.2, ymax = mean.2), fill = "gray", colour = 'black', alpha = 0.5, linetype = 'dashed') +
  geom_ribbon(aes(x = rank, ymin = min.1, ymax = mean.1), fill = "gray", colour = 'black', alpha = 0.5) +
  
  geom_line(aes(x = rank, y = mean.2), color = "black", linetype = 'dashed') +         # Plot individual lines
  geom_line(aes(x = rank, y = mean.1), color = "black") +
  labs( x = "Conservation priority (abundance)", y = "Coverage of species distribution") +
  theme_classic() +
  theme(plot.title = element_blank(),
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14)) +
  scale_x_continuous(trans = "reverse", 
                     breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     labels = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     expand = c(0, 0))+
  scale_y_continuous(breaks = seq(0, 1, by = 0.1))

ggsave('formal.analysis2/figures2/performance.pa.png',  width = 5.8, height = 5, dpi = 800)





#country plot----
priority = raster("formal.analysis2/presence.absence/output/all.ABF/rankmap.tif")

df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')

df1 = df1 %>%
  arrange(rev(Priority)) %>%
  mutate(Country = factor(Country, levels = Country)) 
df1$id = as.numeric(df1$Country)

breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#feebe2", "#fcc5c0", "#f768a1","#c51b8a",'#7a0177')


label_data = df1
number_of_bar = nrow(label_data)
angle =  90 - 360 * (label_data$id-0.5) /number_of_bar 
label_data$hjust=ifelse( angle < -90, 1, 0)

label_data$angle=ifelse(angle < -90, angle+180, angle)
label_data$label = paste(label_data$Country, round(label_data$Priority,1))

ggplot(df1, aes(x=Country, y=Priority, fill = Priority)) + 
  geom_bar(stat="identity", color = 'black') +
  geom_text(data=label_data, aes(x=id, y=Priority+0.03, label=label, hjust=hjust), color="black", size=4, angle= label_data$angle, inherit.aes = FALSE )  +
  ylim(-2,1) +
  theme_minimal() +
  scale_fill_gradientn(colors = colors, values = scales::rescale(breaks))+
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    plot.margin = unit(rep(0.5,4), "cm"),
    legend.position = 'none') +
  coord_polar(start = 0) 

ggsave('formal.analysis2/figures2/country.pa.png',  width = 7, height = 7, dpi = 800)



df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')

df1 = df1 %>%
  arrange(desc(Priority)) %>%
  mutate(Country = factor(Country, levels = Country)) 
df1$id = as.numeric(df1$Country)


label_data = df1
label_data$label = paste(label_data$Country, round(label_data$Priority,1))

ggplot(df1, aes(x=Country, y=Priority, fill = Priority)) + 
  geom_bar(stat="identity", color = 'black') +
  geom_text(aes(x=id, y=Priority + 0.1, label=round(Priority,1)), color="black", size=4, inherit.aes = FALSE )  +
  theme_classic() +
  scale_fill_gradientn(colors = colors, values = scales::rescale(breaks))+
  ylab('Mean priority') +
  scale_y_continuous(breaks = c(0, 0.5, 1), 
                     labels = c(0, 0.5, 1))+
  theme(axis.title.y = element_blank(),
        axis.title.x = element_text(size = 12, color = 'black'),
        panel.grid = element_blank(),
        legend.position = 'none', 
        axis.text = element_text(size = 12, color = 'black'))  + coord_flip()

ggsave('formal.analysis2/figures2/country.pa.png', 
       width = 5, height = 7, dpi = 800)




priority = raster("formal.analysis2/abundance/output/all.ABF/rankmap.tif")
country = st_read('EBBA2abundance/ebba2_grid50x50_v1/EU_cropped_boundary_shp/Europe.shp')
country = st_transform(country, crs(priority))

df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')

df1 = df1 %>%
  arrange(desc(Priority)) %>% 
  mutate(Country = factor(Country, levels = Country))  
df1$id = as.numeric(df1$Country)

breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1)
colors = c("#ffffcc", "#d9f0a3", "#78c679","#31a354",'#006837')


label_data = df1
number_of_bar = nrow(label_data)
angle =  90 - 360 * (label_data$id-0.5) /number_of_bar 
label_data$hjust=ifelse( angle < -90, 1, 0)

label_data$angle=ifelse(angle < -90, angle+180, angle)
label_data$label = paste(label_data$Country, round(label_data$Priority,1))

ggplot(df1, aes(x=Country, y=Priority, fill = Priority)) + 
  geom_bar(stat="identity", color = 'black') +
  geom_text(data=label_data, aes(x=id, y=Priority+0.03, label=label, hjust=hjust), color="black", size=4, angle= label_data$angle, inherit.aes = FALSE )  +
  ylim(-2,1) +
  theme_minimal() +
  scale_fill_gradientn(colors = colors, values = scales::rescale(breaks))+
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    plot.margin = unit(rep(0.5,4), "cm"),
    legend.position = 'none') +
  coord_polar(start = 0) 

ggsave('formal.analysis2/figures2/country.abd.png',  width = 7, height = 7, dpi = 800)



df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')

df1 = df1 %>%
  arrange(desc(Priority)) %>%
  mutate(Country = factor(Country, levels = Country)) 
df1$id = as.numeric(df1$Country)


label_data = df1
label_data$label = paste(label_data$Country, round(label_data$Priority,1))

ggplot(df1, aes(x=Country, y=Priority, fill = Priority)) + 
  geom_bar(stat="identity", color = 'black') +
  geom_text(aes(x=id, y=Priority + 0.1, label=round(Priority,1)), color="black", size=4, inherit.aes = FALSE )  +
  theme_classic() +
  scale_fill_gradientn(colors = colors, values = scales::rescale(breaks))+
  ylab('Mean priority') +
  scale_y_continuous(breaks = c(0, 0.5, 1), 
                     labels = c(0, 0.5, 1))+
  theme(axis.title.y = element_blank(),
        axis.title.x = element_text(size = 12, color = 'black'),
        panel.grid = element_blank(),
        legend.position = 'none', 
        axis.text = element_text(size = 12, color = 'black'))  + coord_flip()

ggsave('formal.analysis2/figures2/country.abd.png', 
       width = 5, height = 7, dpi = 800)




#habitat map####
habitat = c("MED HABITATS", "AGRI & GRASS","INLAND WETLANDS",
            "BOR & TEMP FOREST", "TUNDRA, MIRE & MOOR", 
            "MARINE & COASTAL")


breaks = c(0, 0.7, 0.8, 0.9, 1)

colfunc = list(
  c("#f2f0f7",  "#cbc9e2","#9e9ac8",'#6a51a3'),
  c("#ffffd4",  "#fed98e","#fe9929",'#cc4c02'),
  c("#f6eff7",  "#bdc9e1","#67a9cf",'#02818a'),
  c("#edf8e9",  "#bae4b3","#74c476",'#238b45'),
  c("#feebe2",  "#fbb4b9","#f768a1",'#ae017e'),
  c("#eff3ff",  "#bdd7e7","#6baed6",'#2171b5')
  )



png("formal.analysis2/figures2/habitatmap_abundance.png", width = 3200, height = 4000, res = 600)
par(mfrow=c(3,2), mar = c(1.2,1.2,1.2,1.2)) #set up the plotting space
for (i in 1:6){
  priority = raster(paste("formal.analysis2/abundance/output/", habitat[i], "/rankmap.tif", sep =""))
  colors = colfunc[[i]]
  plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
  box(col = "white")
  plot(country$geometry, fill = NA, add = TRUE, axes = FALSE, lwd = 0.5)
  
}

dev.off()


png("formal.analysis2/figures2/habitatmap_pa.png", width = 3200, height = 4000, res = 600)
par(mfrow=c(3,2), mar = c(1.2,1.2,1.2,1.2)) 
for (i in 1:6){
  priority = raster(paste("formal.analysis2/presence.absence/output/", habitat[i], "/rankmap.tif", sep =""))
  colors = colfunc[[i]]
  plot(priority, col = colors, breaks = breaks, axes = FALSE, frame = FALSE)
  box(col = "white")
  plot(country$geometry, fill = NA, add = TRUE, axes = FALSE, lwd = 0.5)
  
}

dev.off()



#Habitat performance curve-----
pc = read.csv('formal.analysis2/abundance/output/all.ABF.habitat/group_curves.csv', sep = " ")
#pc = read.csv('formal.analysis2/presence.absence/output/all.ABF.habitat/group_curves.csv', sep = " ")

ggplot(pc) +
  scale_fill_identity() +  
  geom_ribbon(aes(x = rank, ymin = min.7, ymax = mean.7), fill = "gray", colour = 'black', alpha = 0.5)+
  geom_line(aes(x = rank, y = mean.1), colour = '#cc4c02', linewidth= .7) +
  geom_line(aes(x = rank, y = mean.2),  colour = '#238b45', linewidth=.7) +
  geom_line(aes(x = rank, y = mean.3), colour = '#ae017e', linewidth= .7) +
  geom_line(aes(x = rank, y = mean.4), colour = '#6a51a3', linewidth= .7) +
  geom_line(aes(x = rank, y = mean.5), colour = '#2171b5', linewidth= .7) +
  geom_line(aes(x = rank, y = mean.6),  colour = '#02818a', linewidth= .7) +
  labs( x = "Conservation priority", y = "Coverage of species distribution") +
  theme_classic() +
  theme(plot.title = element_blank(),
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14)) +
  scale_x_continuous(trans = "reverse", 
                     breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     labels = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     expand = c(0, 0))+
  scale_y_continuous(breaks = seq(0, 1, by = 0.1))

ggsave('formal.analysis2/figures2/performance.abd.habitat.png',  width = 5, height = 4, dpi = 800)
#ggsave('formal.analysis2/figures/performance.pa.habitat.png',  width = 5, height = 4, dpi = 800)




for (i in 1:6){
  Data_f1 = read.csv(paste("formal.analysis2/abundance/output/", habitat[i], "/feature_curves.csv", sep =""), sep = " ")
  Data_f1 = transform(Data_f1, mean=apply(Data_f1[,2:ncol(Data_f1)-1],1, mean, na.rm = TRUE))
  Data_f1 = Data_f1[,c("rank","mean")]
  Data_f1$Habitat = habitat[i]
  if (i > 1) {
    df01 = rbind(df01,Data_f1)
  }else {
    df01 = Data_f1}
}

df01$Habitat = factor(df01$Habitat, levels = unique(habitat))

ggplot(df01, aes(x = rank, y = mean)) +
  geom_line(aes(color = Habitat), linewidth = .7)+
  scale_color_manual(values = c("#cc4c02","#238b45", "#ae017e", "#6a51a3", "#2171b5", "#02818a"))+
  labs( x = "Conservation priority", y = "Coverage of species distribution") +
  theme_classic() +
  theme(plot.title = element_blank(),
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14),
        legend.position = c(0.65,0.3)) +
  scale_x_continuous(trans = "reverse", 
                     breaks = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     labels = c(0, 0.5, 0.7, 0.8, 0.9, 1), 
                     expand = c(0, 0))+
  scale_y_continuous(breaks = seq(0, 1, by = 0.1))


ggsave('formal.analysis2/figures2/performance.abd.habitat2.png',  width = 5, height = 4, dpi = 800)
#ggsave('formal.analysis2/figures/performance.pa.habitat2.png',  width = 5, height = 4, dpi = 800)



#habitat country----
#habitat = c("AGRI & GRASS","BOR & TEMP FOREST","TUNDRA, MIRE & MOOR", 
#            "MED HABITATS", "MARINE & COASTAL", "INLAND WETLANDS")
#breaks = c(0, 0.7, 0.8, 0.9, 1)

colfunc = list(
  c("#ffffd4",  "#fed98e","#fe9929",'#cc4c02'),
  c("#edf8e9",  "#bae4b3","#74c476",'#238b45'),
  c("#feebe2",  "#fbb4b9","#f768a1",'#ae017e'),
  c("#f2f0f7",  "#cbc9e2","#9e9ac8",'#6a51a3'),
  c("#eff3ff",  "#bdd7e7","#6baed6",'#2171b5'),
  c("#f6eff7",  "#bdc9e1","#67a9cf",'#02818a'))

for (i in 1:6){
priority = raster(paste("formal.analysis2/abundance/output/", habitat[i], '/rankmap.tif', sep = ""))
df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')

df1 = df1 %>%
  arrange(desc(Priority)) %>%
  mutate(Country = factor(Country, levels = Country)) 
df1$id = as.numeric(df1$Country)


colors = colfunc[[i]]

label_data = df1
label_data$label = paste(label_data$Country, round(label_data$Priority,1))

ggplot(df1, aes(x=Country, y=Priority, fill = Priority)) + 
  geom_bar(stat="identity", color = 'black') +
  geom_text(aes(x=id, y=Priority + 0.1, label=round(Priority,1)), color="black", size=4, inherit.aes = FALSE )  +
  theme_classic() +
  scale_fill_gradientn(colors = colors, values = scales::rescale(breaks))+
  ylab('Mean priority') +
  scale_y_continuous(breaks = c(0, 0.5, 1), 
                     labels = c(0, 0.5, 1))+
  theme(axis.title.y = element_blank(),
        axis.title.x = element_text(size = 12, color = 'black'),
    panel.grid = element_blank(),
    legend.position = 'none', 
axis.text = element_text(size = 12, color = 'black'))  + coord_flip()

ggsave(paste('formal.analysis2/figures2/country.habitat.abd', habitat[i], '.png',sep = ''), 
       width = 5, height = 7, dpi = 800)
}






#habitat violin plot-----
#habitat = c("AGRI & GRASS","BOR & TEMP FOREST","TUNDRA, MIRE & MOOR", 
#            "MED HABITATS", "MARINE & COASTAL", "INLAND WETLANDS")



for (i in 1:6){
  Data_f1 = read.csv(paste("formal.analysis2/abundance/output/", habitat[i], "/feature_curves.csv", sep =""), sep = " ")
  Data_f1 = transform(Data_f1, mean=apply(Data_f1[,2:ncol(Data_f1)-1],1, mean, na.rm = TRUE))
  
  feature = read.csv(paste("formal.analysis2/abundance/output/", habitat[i], "/features_info.csv", sep =""), sep = " ")
  feature$species = 
    gsub(".*\\\\([^\\\\]+)\\.tif$", "\\1", feature$fname)
  
  feature = feature[,c(1,7)]
  head(feature)
  head(Data_f1)
  
  
  feature$id = colnames(Data_f1)[2:(ncol(Data_f1)-2)]
  feature$cov10 = as.vector(Data_f1[as.integer(0.9*nrow(Data_f1)),2:(ncol(Data_f1)-2)])
  feature$cov30 = as.vector(Data_f1[as.integer(0.7*nrow(Data_f1)),2:(ncol(Data_f1)-2)])
  feature$Main.habitat = habitat[i]
  
  feature1 = feature[,c('species','cov10','Main.habitat')]
  feature1$extent = '10%'
  names(feature1)[2] = 'cov'
  feature2 = feature[,c('species','cov30','Main.habitat')]
  feature2$extent = '30%'
  names(feature2)[2] = 'cov'
  feature = rbind(feature1,feature2)
  feature$cov = as.numeric(feature$cov)
  
  if (i > 1) {
    df01 = rbind(df01,feature)
  }else {
    df01 = feature}
  
}

df01$extent = as.factor(df01$extent)

df.summary = df01 %>%
  group_by(Main.habitat,extent) %>%
  summarise(
    n = n(),
    maxcov = max(cov),
    meancov = mean(cov),
    mincov = min(cov)
  )


df.summary$Main.habitat = factor(df.summary$Main.habitat, 
                                  levels = habitat)

# Define colors for each habitat for 10% and 30% coverage
colors_10 = c('#6a51a3','#cc4c02', '#02818a', '#238b45', '#ae017e',  '#2171b5')
colors_30 = c('#cbc9e2', '#fed98e', '#bdc9e1', '#bae4b3', '#fbb4b9', '#bdd7e7')

# Map the colors to habitat and extent using interaction
colors_combined = c(
  setNames(colors_10, 
           paste(c("MED HABITATS", "AGRI & GRASS", "INLAND WETLANDS", "BOR & TEMP FOREST", "TUNDRA, MIRE & MOOR", 
                   "MARINE & COASTAL"), "10%", sep = ".")),
  setNames(colors_30, 
           paste(c("MED HABITATS", "AGRI & GRASS", "INLAND WETLANDS", "BOR & TEMP FOREST", "TUNDRA, MIRE & MOOR", 
                   "MARINE & COASTAL"), "30%", sep = "."))
)

ggplot(df.summary, aes(Main.habitat, meancov)) +
  geom_bar(aes(fill = interaction(Main.habitat, extent)), stat = "identity",
           position = position_dodge(0.6), width = 0.6, color = 'black')+
  geom_errorbar(
    aes(ymin = mincov, ymax = maxcov, group = extent),
    width = 0.3, position = position_dodge(0.6)
  )+
  scale_fill_manual(values = colors_combined)+
  scale_x_discrete(
    labels = c("AGRI & GRASS" = "Agricultural\ngrassland",
      "BOR & TEMP FOREST" = "Boreal\ntemperate forest",
      "TUNDRA, MIRE & MOOR" = "Tundra, mire\nmoorland",
      "MED HABITATS" = "Mediterranean\nhabitat",
      "MARINE & COASTAL" = "Marine\ncoastal",
      "INLAND WETLANDS" = "Inland\nwetland"))+
  scale_y_continuous(
    breaks = (c(0.2, 0.4, 0.6, 0.8, 1)))+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12, color = 'black'),
        axis.text.y = element_text(size = 12, color = 'black'),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, color = 'black'), 
        legend.position = 'none')+
  ylab('Coverage of species distribution')

ggsave('formal.analysis2/figures2/coverage.habitat.abd.png', 
       width = 5, height = 4, dpi = 800)




#Habitat performance curve-----
pc2 = read.csv('formal.analysis2/abundance/output/all.ABF/feature_curves.csv', sep = " ")
pc2 = transform(pc2, SD=apply(pc2[,2:ncol(pc2)],1, sd, na.rm = TRUE))
pc2 = transform(pc2, mean=apply(pc2[,2:ncol(pc2)-1],1, mean, na.rm = TRUE))

index10.p = pc2$mean[nrow(pc2)*0.9]
index30.p = pc2$mean[nrow(pc2)*0.7]

species = read.csv('EBBA2abundance/specieslist_IUCN.csv')
species = species[,c('Scientific.name','IUCN','Main.habitat')]
feature = read.csv('formal.analysis2/abundance/output/all.ABF/features_info.csv', sep = " ")
feature$species = 
  gsub(".*\\\\([^\\\\]+)\\.tif$", "\\1", feature$fname)

feature = feature[,c(1,7)]


feature$id = colnames(pc2)[2:(ncol(pc2)-3)]
feature$cov10 = as.vector(pc2[0.9*nrow(pc2),2:(ncol(pc2)-3)])
feature$cov30 = as.vector(pc2[0.7*nrow(pc2),2:(ncol(pc2)-3)])

species$species = gsub(" ", "_", species$Scientific.name)
feature = merge(feature, species, by = 'species')
feature1 = feature[,c('species','cov10','IUCN','Main.habitat')]
feature1$extent = '10%'
names(feature1)[2] = 'cov'
feature2 = feature[,c('species','cov30','IUCN','Main.habitat')]
feature2$extent = '30%'
names(feature2)[2] = 'cov'
feature = rbind(feature1,feature2)
feature$cov = as.numeric(feature$cov)
feature$IUCN = as.factor(feature$IUCN)
feature$IUCN = factor(feature$IUCN, levels = 1:6, labels = c("LC", "NT", "VU", "EN", "CR", "RE"))
feature = feature[feature$IUCN!='RE',]

df.summary = feature %>%
  group_by(Main.habitat,extent) %>%
  summarise(
    n = n(),
    maxcov = max(cov),
    meancov = mean(cov),
    mincov = min(cov)
  )
df.summary = df.summary[df.summary$Main.habitat %in% habitat,]

df.summary$Main.habitat = factor(df.summary$Main.habitat, 
                                  levels = habitat)



ggplot(df.summary, aes(Main.habitat, meancov)) +
  geom_bar(aes(fill = interaction(Main.habitat, extent)), stat = "identity",
           position = position_dodge(0.6), width = 0.6, color = 'black')+
  geom_errorbar(
    aes(ymin = mincov, ymax = maxcov, group = extent),
    width = 0.3, position = position_dodge(0.6)
  )+
  scale_fill_manual(values = colors_combined)+
  scale_x_discrete(
    labels = c("AGRI & GRASS" = "Agricultural\ngrassland",
               "BOR & TEMP FOREST" = "Boreal\ntemperate forest",
               "TUNDRA, MIRE & MOOR" = "Tundra, mire\nmoorland",
               "MED HABITATS" = "Mediterranean\nhabitat",
               "MARINE & COASTAL" = "Marine\ncoastal",
               "INLAND WETLANDS" = "Inland\nwetland"))+
  scale_y_continuous(
    breaks = (c(0.2, 0.4, 0.6, 0.8, 1)))+
  theme_classic()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12, color = 'black'),
        axis.text.y = element_text(size = 12, color = 'black'),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, color = 'black'), 
        legend.position = 'none')+
  ylab('Coverage of species distribution')

ggsave('formal.analysis2/figures2/coverage.habitat.abd.fullzonation.png', 
       width = 5, height = 4, dpi = 800)


#protected areas-----
####country protected model#######
pa.country = read.csv('formal.analysis2/figures/pa.country.csv')
pa.country = pa.country %>%
  group_by(country_name) %>%
  summarise(country.area = sum(country_area),
            protected.area = sum(total_area))
pa.country$protected.percent = pa.country$protected.area/pa.country$country.area

priority = raster("formal.analysis2/presence.absence/output/all.ABF/rankmap.tif")
df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')
pa.country = pa.country[pa.country$country_name %in% unique(df1$Country),]
pa.country = merge(pa.country, df1, by.x = 'country_name', by.y = 'Country')

pa.country$mean.pa.percent = sum(pa.country$protected.area)/sum(pa.country$country.area)
pa.country$protected.ratio = pa.country$protected.percent/pa.country$mean.pa.percent

lm = lm(protected.ratio~Priority, data = pa.country)
summary(lm)
pa.country$res = resid(lm)
pa.country$pred = predict(lm)


ggplot(pa.country, aes(x = Priority, y = protected.ratio)) +
  geom_smooth(method = "lm",  color = "grey30", fill = 'grey90') +
  geom_segment(aes(xend = Priority, yend = pred), alpha = 0.5) +
  scale_y_continuous(labels = scales::number_format(accuracy = 1))+
  scale_color_gradient2(low = "red4", mid = "white", high = "blue4") +  # Colors to use here
  guides(color = FALSE) +
  geom_point(aes(fill = res, size = Priority), shape = 21, size = 2) + 
  scale_fill_gradient2(low = "red4", mid = "white", high = "blue4") + # Color mapped here
  theme_classic()+  
  geom_text_repel(aes(label = country_name, color = res, size = abs(res)), max.overlaps = 15)+
  xlab('Mean country priority') +
  ylab('Protected ratio') +
  theme(legend.position = 'none',
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14))

ggsave('formal.analysis2/figures2/protected.country.abd.png',  width = 5, height = 3.61, dpi = 800)





#iba
pa.country = read.csv('formal.analysis2/figures/iba.country.csv')
pa.country = pa.country %>%
  group_by(country_name) %>%
  summarise(country.area = sum(country_area),
            protected.area = sum(total_area))
pa.country$protected.percent = pa.country$protected.area/pa.country$country.area

priority = raster("formal.analysis2/presence.absence/output/all.ABF/rankmap.tif")
df1 = as.data.frame(cbind(country$NAME,extract(priority, country, fun = mean, na.rm = TRUE)))
df1$V2 = as.numeric(df1$V2)
df1 = na.omit(df1)
df1 = df1 %>% group_by(V1) %>% summarise(V2 = mean(V2))
df1 = df1[df1$V1!='Russia'& df1$V1!='Turkey'& df1$V1!='Andorra'& df1$V1!='Liechtenstein'
          & df1$V1!='Malta'& df1$V1!='Monaco'& df1$V1!='San Marino'& df1$V1!='Belarus',]
names(df1) = c('Country', 'Priority')
pa.country = pa.country[pa.country$country_name %in% unique(df1$Country),]
pa.country = merge(pa.country, df1, by.x = 'country_name', by.y = 'Country')

pa.country$mean.pa.percent = sum(pa.country$protected.area)/sum(pa.country$country.area)
pa.country$protected.ratio = pa.country$protected.percent/pa.country$mean.pa.percent

lm = lm(protected.ratio~Priority, data = pa.country)
summary(lm)
pa.country$res = resid(lm)
pa.country$pred = predict(lm)


ggplot(pa.country, aes(x = Priority, y = protected.ratio)) +
  geom_smooth(method = "lm",  color = "grey30", fill = 'grey90') +
  geom_segment(aes(xend = Priority, yend = pred), alpha = 0.5) +
  scale_y_continuous(labels = scales::number_format(accuracy = 1))+
  scale_color_gradient2(low = "red4", mid = "white", high = "blue4") +  # Colors to use here
  guides(color = FALSE) +
  geom_point(aes(fill = res, size = Priority), shape = 21, size = 2) + 
  scale_fill_gradient2(low = "red4", mid = "white", high = "blue4") + # Color mapped here
  theme_classic()+  
  geom_text_repel(aes(label = country_name, color = res, size = abs(res)), max.overlaps = 15)+
  xlab('Mean country priority') +
  ylab('Protected ratio') +
  theme(legend.position = 'none',
        axis.text = element_text(color = 'black', size = 12),
        axis.title = element_text(color = 'black', size = 14))

ggsave('formal.analysis2/figures2/iba.country.abd.png',  width = 5, height = 3.61, dpi = 800)



















####grid protected model#######

# Load libraries
library(sf)
library(raster)
library(ggplot2)
library(scales)

# === Load PA grid data ===
pa.grid = read.csv('formal.analysis2/figures/pa.grid.csv')
pa.grid$protected.percent = pa.grid$total_area / pa.grid$grid_area
pa.grid$mean.pa.percent = sum(pa.grid$total_area) / sum(pa.grid$grid_area)
pa.grid$protected.ratio = pa.grid$protected.percent / pa.grid$mean.pa.percent
pa.grid$type = "PA"

# === Load IBA grid data ===
iba.grid = read.csv('formal.analysis2/figures/iba.grid.csv')
iba.grid$protected.percent = iba.grid$total_area / iba.grid$grid_area
iba.grid$mean.iba.percent = sum(iba.grid$total_area) / sum(iba.grid$grid_area)
iba.grid$protected.ratio = iba.grid$protected.percent / iba.grid$mean.iba.percent
iba.grid$type = "IBA"

# === Load EBBA grid and priority raster ===
priority = raster("formal.analysis2/abundance/output/all.ABF/rankmap.tif")
EBBA.grid = st_read("formal.analysis2/ebba2_grid50x50_v1.shp")
EBBA.grid = EBBA.grid[!is.na(EBBA.grid$include) & EBBA.grid$include != 0, ]

# Extract mean priority per grid cell
df1 = as.data.frame(cbind(EBBA.grid$cell50x50, extract(priority, EBBA.grid, fun = mean, na.rm = TRUE)))
names(df1) = c('grid', 'Priority')
df1$Priority = as.numeric(df1$Priority)
df1 = na.omit(df1)

# === Merge priority values into PA and IBA ===
pa.grid = merge(pa.grid, df1, by.x = 'grid_name', by.y = 'grid')
iba.grid = merge(iba.grid, df1, by.x = 'grid_name', by.y = 'grid')

# === Drop mean.* column to align names ===
pa.clean = subset(pa.grid, select = -mean.pa.percent)
iba.clean = subset(iba.grid, select = -mean.iba.percent)

# === Combine PA and IBA ===
combined.grid = rbind(pa.clean, iba.clean)

# === Fit linear models ===
lm.pa <- lm(protected.ratio ~ Priority, data = pa.clean)
lm.iba <- lm(protected.ratio ~ Priority, data = iba.clean)

# === Extract slope and R² ===
pa.slope <- coef(lm.pa)[2]
pa.r2 <- summary(lm.pa)$r.squared

iba.slope <- coef(lm.iba)[2]
iba.r2 <- summary(lm.iba)$r.squared

# === Format labels ===
label.pa <- sprintf("PA:  β = %.2f, R² = %.2f", pa.slope, pa.r2)
label.iba <- sprintf("IBA: β = %.2f, R² = %.2f", iba.slope, iba.r2)

# === Plot ===
ggplot(combined.grid, aes(x = Priority, y = protected.ratio, color = type, fill = type)) +
  geom_smooth(method = "lm", linewidth = 0.7, alpha = 0.2) +
  annotate("text", x = 0.4, y = 0.55,
           label = label.pa, hjust = 0, size = 4.2, color = "black") +
  annotate("text", x = 0.4, y = 0.45,
           label = label.iba, hjust = 0, size = 4.2, color = "red4") +
  scale_color_manual(values = c("PA" = "black", "IBA" = "red4")) +
  scale_fill_manual(values = c("PA" = "black", "IBA" = "red4")) +
  scale_y_continuous(labels = number_format(accuracy = 0.1)) +
  theme_classic() +
  xlab("Grid priority") +
  ylab("Protected ratio") +
  theme(
    legend.title = element_blank(),
    legend.position = c(0.2, 0.8),
    axis.text = element_text(color = 'black', size = 12),
    axis.title = element_text(color = 'black', size = 14),
    legend.text = element_text(color = 'black', size = 12)
  )



#ggplot(pa.grid, aes(x = Priority, y = protected.ratio)) +
#  geom_point(aes(size = Priority), shape = 21, color = 'grey80', size = 1) +
#  geom_smooth(method = "lm",  color = "black", fill = 'grey30', linewidth = 0.7) +
#  scale_y_continuous(labels = scales::number_format(accuracy = 1))+
#  guides(color = FALSE) +
#  theme_classic()+  
#  xlab('Grid priority') +
#  ylab('Protected ratio') +
#  theme(legend.position = 'none',
#        axis.text = element_text(color = 'black', size = 12),
#        axis.title = element_text(color = 'black', size = 14))

ggsave('formal.analysis2/figures2/protected.grid.abd.png',  width = 4, height = 3.61, dpi = 800)








#maps protected vs. priority
EBBA.grid = st_transform(EBBA.grid, crs(priority))
EBBA.grid = merge(EBBA.grid, pa.grid, by.x = 'cell50x50', by.y = 'grid_name')

grid_sf = EBBA.grid %>%
  mutate(
    protected_class = ifelse(protected.ratio >= 1, "HighProt", "LowProt"),
    priority_class = case_when(
      Priority < 0.7 ~ "Below30%",
      Priority < 0.9 ~ "Top30%",
      TRUE ~ "Top10%"
    ),
    bi_class = paste(protected_class, priority_class, sep = "_")
  )


my_colors = c(
  "LowProt_Below30%" = "#ffcccc",  
  "LowProt_Top30%"   = "#ff6666",  
  "LowProt_Top10%"   = "red3",     
  
  "HighProt_Below30%" = "#cce5ff", 
  "HighProt_Top30%"   = "#66b2ff", 
  "HighProt_Top10%"   = "blue3"    
)

grid_sf$bi_class = factor(grid_sf$bi_class, levels = c(
  "LowProt_Below30%",
  "LowProt_Top30%",
  "LowProt_Top10%",
  "HighProt_Below30%",
  "HighProt_Top30%",
  "HighProt_Top10%"
))

ggplot() +
  geom_sf(data = grid_sf, aes(fill = bi_class), color = NA) +
  geom_sf(data = country, fill = NA, color = "black", size = 0.3) +
  scale_fill_manual(values = my_colors, name = "Class Protect_Priority") +
  coord_sf(
    xlim = c(2500000, 6500000), 
    ylim = c(1300000, 5500000),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

ggsave('formal.analysis2/figures2/protected.grid.abd.map.png',  width = 4, height = 3.61, dpi = 800)

#EBBA.grid = st_transform(EBBA.grid, crs(priority))
#EBBA.grid = merge(EBBA.grid, pa.grid, by.x = 'cell50x50', by.y = 'grid_name')
#sppolygon = EBBA.grid %>% dplyr::select(10, geometry)
#spraster = st_rasterize(sppolygon)
#breaks = c(-1.2, -1, -0.8, -0.6, -0.4, -0.2, 0, 0.2, 0.4, 0.6, 0.8, 1, 2, 3, 4)
#if (is.na(st_crs(spraster))) {
#  st_crs(spraster) = st_crs(country)}


#breaks = c(-1.2, -1, -0.8, -0.6, -0.4, -0.2, 0, 0.2, 0.4, 0.6, 0.8, 1, 2, 3, 4)
#color_palette = colorRampPalette(c("red4", "white", "blue4"))
#colors = color_palette(length(breaks) - 1)
#colors_transparent = sapply(colors, adjustcolor, alpha.f = 0.7)

#png("formal.analysis2/figures2/protected_map_abd.png", width = 3600, height = 3600, res = 600)
#plot(spraster, col = colors_transparent, breaks = breaks, main = NULL, axes = FALSE, frame = FALSE, reset = FALSE)
#plot(st_geometry(country), add = TRUE, border = 'black', lwd = 1.5)
#dev.off()






#protectd areas - habitat specific----
pa.grid = read.csv('formal.analysis2/figures/pa.grid.csv')
pa.grid$protected.percent = pa.grid$total_area/pa.grid$grid_area
pa.grid$mean.pa.percent = sum(pa.grid$total_area)/sum(pa.grid$grid_area)
pa.grid$protected.ratio = pa.grid$protected.percent/pa.grid$mean.pa.percent
EBBA.grid = st_read("formal.analysis2/ebba2_grid50x50_v1.shp")
EBBA.grid = EBBA.grid[!is.na(EBBA.grid$include) & EBBA.grid$include != 0,]

habitat = c("AGRI & GRASS","BOR & TEMP FOREST","TUNDRA, MIRE & MOOR", 
            "MED HABITATS", "MARINE & COASTAL", "INLAND WETLANDS")

for (i in 1:6){
  priority = raster(paste("formal.analysis2/abundance/output/", habitat[i], "/rankmap.tif", sep =""))
  df1 = as.data.frame(cbind(EBBA.grid$cell50x50,extract(priority, EBBA.grid, fun = mean, na.rm = TRUE)))
  df1$V2 = as.numeric(df1$V2)
  df1 = na.omit(df1)
  names(df1) = c('grid', 'Priority')
  df1 = merge(pa.grid, df1, by.x = 'grid_name', by.y = 'grid')
  df1$habitat = habitat[i]
  
  if (i > 1) {
    df01 = rbind(df01,df1)
  }else {
    df01 = df1}
  
}


#write.csv(df01,'formal.analysis2/figures2/habitat.csv')

df01 = read.csv('formal.analysis2/figures2/habitat.csv')
df01$habitat = factor(df01$habitat, levels = habitat)

lm = lm(protected.ratio~Priority*habitat, data = df01)
summary(lm)
pa.grid$res = resid(lm)
pa.grid$pred = predict(lm)



dat = ggpredict(lm, terms = c("Priority","habitat"))

colors_10 = c('#cc4c02', '#238b45', '#ae017e', '#6a51a3', '#2171b5', '#02818a')
colors_30 = c('#fed98e', '#bae4b3', '#fbb4b9', '#cbc9e2', '#bdd7e7', '#bdc9e1')

ggplot(dat, aes(x = x, y = predicted, color = group, fill = group)) +
  geom_line(linewidth = 0.7) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.1, color = NA) +
  theme_classic() +
  scale_color_manual(values = colors_10) +
  scale_fill_manual(values = colors_10) +
  xlab('Habitat-specific grid priority') +
  ylab('Protected ratio') +
  theme(
    legend.position = 'none',
    plot.title = element_blank(),
    axis.text = element_text(color = 'black', size = 12),
    axis.title = element_text(color = 'black', size = 14)
  )


ggsave('formal.analysis2/figures2/protected.habitat.abd.png', width = 4, height = 3.61, dpi = 800)












#Appendix IUCN----
pc2 = read.csv('formal.analysis2/abundance/output/all.ABF.unweighted/feature_curves.csv', sep = " ")
pc2 = transform(pc2, SD=apply(pc2[,2:ncol(pc2)],1, sd, na.rm = TRUE))
pc2 = transform(pc2, mean=apply(pc2[,2:ncol(pc2)-1],1, mean, na.rm = TRUE))

index10.p = pc2$mean[nrow(pc2)*0.9]
index30.p = pc2$mean[nrow(pc2)*0.7]

species = read.csv('EBBA2abundance/specieslist_IUCN.csv')
species = species[,c('Scientific.name','IUCN','Main.habitat')]
feature = read.csv('formal.analysis2/abundance/output/all.ABF.unweighted/features_info.csv', sep = " ")
feature$species = 
  gsub(".*\\\\([^\\\\]+)\\.tif$", "\\1", feature$fname)

feature = feature[,c(1,7)]


feature$id = colnames(pc2)[2:(ncol(pc2)-3)]
feature$cov10 = as.vector(pc2[0.9*nrow(pc2),2:(ncol(pc2)-3)])
feature$cov30 = as.vector(pc2[0.7*nrow(pc2),2:(ncol(pc2)-3)])

species$species = gsub(" ", "_", species$Scientific.name)
feature = merge(feature, species, by = 'species')
feature1 = feature[,c('species','cov10','IUCN','Main.habitat')]
feature1$extent = '10%'
names(feature1)[2] = 'cov'
feature2 = feature[,c('species','cov30','IUCN','Main.habitat')]
feature2$extent = '30%'
names(feature2)[2] = 'cov'
feature = rbind(feature1,feature2)
feature$cov = as.numeric(feature$cov)
feature$IUCN = as.factor(feature$IUCN)
feature$IUCN = factor(feature$IUCN, levels = 1:6, labels = c("LC", "NT", "VU", "EN", "CR", "RE"))
feature = feature[feature$IUCN!='RE',]

df.summary = feature %>%
  group_by(IUCN,extent) %>%
  summarise(
    n = n(),
    maxcov = max(cov),
    meancov = mean(cov),
    mincov = min(cov)
  )


ggplot(df.summary, aes(IUCN, meancov)) +
  geom_bar(aes(group = interaction(IUCN, extent)), stat = "identity",
           position = position_dodge(0.6), width = 0.6, color = 'black', fill = 'white')+
  geom_errorbar(
    aes(ymin = mincov, ymax = maxcov, group = extent),
    width = 0.3, position = position_dodge(0.6)
  )+
  scale_y_continuous(
    breaks = (c(0.2, 0.4, 0.6, 0.8, 1)))+
  theme_classic()+
  theme(axis.text.x = element_text(size = 12, color = 'black'),
        axis.text.y = element_text(size = 12, color = 'black'),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14, color = 'black'), 
        legend.position = 'none')+
  ylab('Coverage of species distribution')

ggsave('formal.analysis2/figures/coverage.iucn.abd.unweightzonation.png', 
       width = 5, height = 4, dpi = 800)


