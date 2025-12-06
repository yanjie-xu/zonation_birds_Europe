library(tidyverse)
library(sf)
library(stars)
library(reshape)
library(dplyr)
library(raster)
library(viridis)
library(stringr)


#species list----
splist = read.csv('EBBA2abundance/EBBAspecieslist.csv')
names(splist)[c(7,11,12)] = c('Ngrid', 'EU_SPEC', 'EU_ANNEX')
splist$Main.habitat[splist$Main.habitat == ''] = NA
splist.native = splist[splist$Native.Non.native == 'Native',]
#559 species 

unique(splist.native$EU_SPEC)
unique(splist.native$EU_ANNEX)

splist.native = splist.native %>% 
  mutate(EU_SPEC = recode(EU_SPEC, `N` = 1,
                                   `SPEC 3`= 2,
                                   `SPEC 2`= 3,
                                   `SPEC 1`= 4))%>% 
  mutate(EU_ANNEX = recode(EU_ANNEX, `N` = 1,
                                 `ANNEX I`= 2,
                                 `ANNEX I *`= 2))


#redlist - 544 species
redlist.europe = read.csv('EBBA2abundance/population_trend_Birdlife_Europe.csv')
names(redlist.europe) 
redlist.europe = redlist.europe %>%
  mutate(across('Scientific_name', str_replace, 'Curruca', 'Sylvia'))%>%
  mutate(across('Scientific_name', str_replace, '  ', ' '))

#559 - 517 -533 species # we removed 26 species that are not regular breeders in our study area
splist.native = merge(splist.native, redlist.europe, by.x = 'Scientific.name', by.y = 'Scientific_name')
#write.csv(splist.native, 'EBBA2abundance/specieslist_IUCN.csv')

#splist.native.na = splist.native[is.na(splist.native$IUCN_Europe_category),]
#splist.native.na = splist.native.na[,1:12]
#splist.native.na = merge(splist.native.na, redlist.europe, by.x = 'English.name', by.y = 'Common_name', all.x = T)
#write.csv(splist.native.na, 'EBBA2abundance/specieslist_noIUCN.csv')

unique(splist.native$IUCN_Europe_category)

splist.native = splist.native %>% 
  mutate(IUCN = recode(IUCN_Europe_category, `LC` = 1,
                          `NT`= 2,
                          `NT*`= 2,
                          `NT?`= 2,
                          `NT??`= 2,
                          `NT???`= 2,
                          `NT\xb0`= 2,
                          `VU`= 3,
                          `VU?`= 3,
                          `VU??`= 3,
                          `EN`= 4,
                          `EN?`= 4,
                          `CR (PE)`= 5,
                          `CR`= 5,
                          `RE`= 6))

summary(as.factor(splist.native$IUCN))


spec_data = readxl::read_excel("E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/SPEC.xlsx")
names(spec_data)[c(1,3)] = c("Scientific.name", "SPEC")
spec_data$Scientific.name = as.character(spec_data$Scientific.name)
spec_data$Scientific.name = str_replace(spec_data$Scientific.name, "^\\s*Curruca", "Sylvia")
spec_data = spec_data[,1:3]

splist.native = merge(splist.native, spec_data, by = "Scientific.name", all.x = TRUE)
splist.native$SPEC = as.character(splist.native$SPEC)
unique(splist.native$SPEC)
splist.native <- splist.native %>%
  mutate(SPEC = str_trim(SPEC),
         SPEC_category = recode(SPEC,
                       "SPEC 1" = 4,
                       "SPEC 2" = 3,
                       "SPEC 3" = 2,
                       "Non-SPEC" = 1,
                       "Non-SPECe" = 1))
summary(as.factor(splist.native$SPEC_category))

#write.csv(splist.native, 'EBBA2abundance/specieslist_IUCN.csv')


#50KM grid - ebba2 abundance----
splist.native = read.csv('EBBA2abundance/specieslist_IUCN.csv')
EBBA.grid = st_read("formal.analysis2/ebba2_grid50x50_v1.shp")

#Here to remove the grids outside the study area
EBBA.grid = EBBA.grid[!is.na(EBBA.grid$include) & EBBA.grid$include != 0,]

ebba2 = read.csv("EBBA2abundance/ebba2_data_abundance_50km.csv", sep = ";")
ebba2 = ebba2 %>% 
  mutate(abundance = recode(abundance, `A` = sqrt(1*9),
                          `B`= sqrt(10*99),
                          `C`= sqrt(100*999),
                          `D`= sqrt(1000*9999),
                          `E`= sqrt(10000*99999),
                          `F`= sqrt(100000*999999)))
ebba2$abundance = ebba2$abundance %>% replace_na(0)

#remove non-native species from ebba2
ebba2 = ebba2[ebba2$birdlife_scientific_name %in% splist.native$Scientific.name,]

#make sure all of the observations fall in the grids
#EBBA_grid_NA = ebba2[!(ebba2$cell50x50 %in% EBBA.grid$cell50x50),]
#unique(EBBA_grid_NA$cell50x50)

#Species-specific abundance ratser maps
ebba2$birdlife_scientific_name = sub(" ", "_", ebba2$birdlife_scientific_name)
tebba2 = cast(ebba2, cell50x50  ~ birdlife_scientific_name, value= "abundance")
tebba2[is.na(tebba2)] = 0

EBBA_grid_ebba2 = merge(EBBA.grid, tebba2, by = "cell50x50")
class(EBBA_grid_ebba2)
#save(EBBA_grid, EBBA_grid_ebba2, file="EBBAgrids.RData")



# --- Load country polygons using rnaturalearth ---
library(rnaturalearth)
library(rnaturalearthdata)
library(sf)


countries = ne_countries(scale = "medium", returnclass = "sf")
europe = countries[countries$continent == "Europe", ]
europe = st_transform(europe, crs = st_crs(EBBA_grid_ebba2))
EBBA_grid_ebba2 = st_join(EBBA_grid_ebba2, europe["iso_a2"])

# 1. Alectoris rufa: zero in UK (iso_a2 == "GB")
if ("Alectoris_rufa" %in% colnames(EBBA_grid_ebba2)) {
  EBBA_grid_ebba2$Alectoris_rufa[EBBA_grid_ebba2$iso_a2 == "GB"] <- 0
}

# 2. Tadorna ferruginea: keep only in SE Europe
se_europe_codes <- c("RO", "BG", "GR", "TR", "CY", "AL", "MK", "RS", "MD")
if ("Tadorna_ferruginea" %in% colnames(EBBA_grid_ebba2)) {
  EBBA_grid_ebba2$Tadorna_ferruginea[!(EBBA_grid_ebba2$iso_a2 %in% se_europe_codes)] <- 0
}

# 3. Remove central European records from 3 goose species
central_europe_codes = c("DE", "PL", "CZ", "SK", "AT", "HU", "CH", "SI", "HR", "NL")
goose_species = c("Anser_albifrons", "Anser_brachyrhynchus", "Anser_fabalis")

for (sp in goose_species) {
  if (sp %in% colnames(EBBA_grid_ebba2)) {
    EBBA_grid_ebba2[[sp]][EBBA_grid_ebba2$iso_a2 %in% central_europe_codes] = 0
  }
}

EBBA_grid_ebba2$Anser_albifrons[is.na(EBBA_grid_ebba2$iso_a2)] = 0


# rasterize based on geometry and a column for "value"
pdf(file = "E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance_grid.pdf")
colfunc = c('grey80','#c7e9c0','#a1d99b','#74c476','#41ab5d','#238b45','#005a32')

for (i in 4:(ncol(EBBA_grid_ebba2)-2)){
sppolygon = EBBA_grid_ebba2 %>% dplyr::select(i, geometry)

if (sum(as.data.frame(sppolygon)[,1]) > 0){
  spraster = st_rasterize(sppolygon)
ncols = length(unique(sppolygon[[1]]))
plot(spraster, col = colfunc[1:ncols])
write_stars(spraster, paste("formal.analysis2/abundance/input/",names(EBBA_grid_ebba2)[i],".tif", sep = ""))
}
}

dev.off()




#FEATURES txt----
files2 = list.files('formal.analysis2/presence.absence/input')
files = list.files('formal.analysis2/abundance/input')
files_to_remove = c(files[!files %in% files2], files2[!files2 %in% files])
files = files[!files %in% files_to_remove]

ebba2.splist = sub('.tif$','', files)

head(splist.native)
splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)
zonation.feature = splist.native[splist.native$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
zonation.feature$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                  zonation.feature$Scientific.name, '.tif', sep = '')


write.csv(zonation.feature,'formal.analysis2/abundance/features.csv')

zonation.feature = zonation.feature[,2:3]
names(zonation.feature) = c("weight", "filename")
write.table(zonation.feature, 'formal.analysis2/abundance/features.txt', append = FALSE, sep = " ", 
            row.names = F, col.names = T)





#iucn redlist weights
files2 = list.files('formal.analysis2/presence.absence/input')
files = list.files('formal.analysis2/abundance/input')
files_to_remove = c(files[!files %in% files2], files2[!files2 %in% files])
files = files[!files %in% files_to_remove]

ebba2.splist = sub('.tif$','', files)

head(splist.native)
splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)
zonation.feature = splist.native[splist.native$Scientific.name %in% ebba2.splist,c('Scientific.name','IUCN')]
zonation.feature$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                  zonation.feature$Scientific.name, '.tif', sep = '')


write.csv(zonation.feature,'formal.analysis2/abundance/features.iucn.csv')

zonation.feature = zonation.feature[,2:3]
names(zonation.feature) = c("weight", "filename")
write.table(zonation.feature, 'formal.analysis2/abundance/features.iucn.txt', append = FALSE, sep = " ", 
            row.names = F, col.names = T)


#group, presensence absence weight 0
files2 = list.files('formal.analysis2/presence.absence/input')
files = list.files('formal.analysis2/abundance/input')
files_to_remove = c(files[!files %in% files2], files2[!files2 %in% files])
files = files[!files %in% files_to_remove]

ebba2.splist = sub('.tif$','', files)

splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)
zonation.feature = splist.native[splist.native$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
zonation.feature$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                  zonation.feature$Scientific.name, '.tif', sep = '')
zonation.feature$group = 1

zonation.feature2 = splist.native[splist.native$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
zonation.feature2$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/presence.absence/input/',
                                  zonation.feature2$Scientific.name, '.tif', sep = '')

zonation.feature2$SPEC_category = 0
zonation.feature2$group = 2

zonation.feature = rbind(zonation.feature, zonation.feature2)

zonation.feature = zonation.feature[,2:4]
names(zonation.feature) = c("weight", "filename", "group")
write.table(zonation.feature, 'formal.analysis2/abundance/features_group.txt', append = FALSE, sep = " ", 
            row.names = F, col.names = T)



#group, habitat specific weight 0
splist.native = read.csv('EBBA2abundance/specieslist_IUCN.csv')

files2 = list.files('formal.analysis2/presence.absence/input')
files = list.files('formal.analysis2/abundance/input')
files_to_remove = c(files[!files %in% files2], files2[!files2 %in% files])
files = files[!files %in% files_to_remove]

ebba2.splist = sub('.tif$','', files)

splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)
zonation.feature = splist.native[splist.native$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
zonation.feature$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                  zonation.feature$Scientific.name, '.tif', sep = '')
zonation.feature = zonation.feature[,2:3]
names(zonation.feature) = c("weight", "filename")
zonation.feature$group = 7

habitat = c("AGRI & GRASS","BOR & TEMP FOREST","TUNDRA, MIRE & MOOR", 
            "MED HABITATS", "MARINE & COASTAL", "INLAND WETLANDS")

for (i in 1:length(habitat)){
  zonation.feature2 = splist.native[splist.native$Main.habitat == habitat[i] & is.na(splist.native$Main.habitat)==FALSE,]
  zonation.feature2 = zonation.feature2[zonation.feature2$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
  zonation.feature2$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                    zonation.feature2$Scientific.name, '.tif', sep = '')
  
  zonation.feature2 = zonation.feature2[,2:3]
  names(zonation.feature2) = c("weight", "filename")
  zonation.feature2$weight = 0
  zonation.feature2$group = i
  zonation.feature = rbind(zonation.feature, zonation.feature2)
  
}

write.table(zonation.feature, 'formal.analysis2/abundance/features_habitat.txt', append = FALSE, sep = " ", 
            row.names = F, col.names = T)







#haibitat specific analysis----
ebba2.splist = sub('.tif$',"",files)

habitat = unique(na.omit(splist.native$Main.habitat))
splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)

for (i in 1:length(habitat)){
  zonation.feature = splist.native[splist.native$Main.habitat == habitat[i] & is.na(splist.native$Main.habitat)==FALSE,]
  zonation.feature = zonation.feature[zonation.feature$Scientific.name %in% ebba2.splist,c('Scientific.name','SPEC_category')]
  zonation.feature$filename = paste('E:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis2/abundance/input/',
                                    zonation.feature$Scientific.name, '.tif', sep = '')
  
  write.csv(zonation.feature,paste('formal.analysis2/abundance/features_',habitat[i],'.csv', sep = ''))
  
  zonation.feature = zonation.feature[,2:3]
  names(zonation.feature) = c("weight", "filename")
  write.table(zonation.feature, paste('formal.analysis2/abundance/features_',habitat[i],'.txt', sep = ''), append = FALSE, sep = " ", 
              row.names = F, col.names = T)
  
}
  
  
  
  
  
  
  
  
  
  




#check the distribution of NAs--------
splist = read.csv('EBBA2abundance/EBBAspecieslist.csv')
EBBA.grid = st_read("EBBA2abundance/ebba2_grid50x50_v1/ebba2_grid50x50_v1.shp")
ebba2 = read.csv("EBBA2abundance/ebba2_data_abundance_50km.csv", sep = ";")
ebba2 = ebba2 %>% 
  mutate(abundance = recode(abundance, `A` = 0,
                            `B`= 0,
                            `C`= 0,
                            `D`= 0,
                            `E`= 0,
                            `F`= 0))
ebba2$abundance = ebba2$abundance %>% replace_na(1)

#remove non-native species from ebba2
ebba2 = ebba2[ebba2$birdlife_scientific_name %in% splist.native$Scientific.name,]

#make sure all of the observations fall in the grids
EBBA_grid_NA = ebba2[!(ebba2$cell50x50 %in% EBBA.grid$cell50x50),]
unique(EBBA_grid_NA$cell50x50)

#Species-specific abundance ratser maps
ebba2$birdlife_scientific_name = sub(" ", "_", ebba2$birdlife_scientific_name)
tebba2 = cast(ebba2, cell50x50  ~ birdlife_scientific_name, value= "abundance")
tebba2[is.na(tebba2)] = 0
head(tebba2)

nas.grid = data.frame(cell50x50 = tebba2[,1], nrspecies = rowSums(tebba2[,2:ncol(tebba2)]))
EBBA_grid_ebba2 = merge(EBBA.grid, nas.grid, by = "cell50x50")
class(EBBA_grid_ebba2)


# rasterize based on geometry and a column for "value"
pdf(file = "ebba2_NAs_abundance_grid.pdf")

colfunc <- colorRampPalette(c("royalblue","springgreen","yellow","red"))

sppolygon = EBBA_grid_ebba2 %>% dplyr::select(2, geometry)
  spraster = st_rasterize(sppolygon)
  plot(spraster,col = colfunc(105))
  write_stars(spraster, paste("data/zonation_input_abd/",names(EBBA_grid_ebba2)[i],".tif", sep = ""))

dev.off()



# Result map ----


priority = raster("1_w_output_abd/rankmap.tif")
EU = st_read('D:/Postdoc-Helsinki/project/review2/Europe/Europe.shp')
EU = st_transform(EU, crs(newproj2))
newproj = "+proj=longlat +datum=WGS84"
newproj2 = "+proj=laea +lat_0=52 +lon_0=10 +x_0=4321000 +y_0=3210000 +ellps=GRS80 +units=m +no_defs"
priority = projectRaster(priority, newproj2)
priority = as(priority, "SpatialPixelsDataFrame")
priority_df = as.data.frame(priority)
colnames(priority_df) <- c("value", "x", "y")

plot(priority, col = colfunc(100), axes=F, frame=FALSE)
box(col = "white")
plot(EU$geometry, fill =NA, add =T, axes=F)



worldmap = map_data ("world")
europe = subset(worldmap, region %in% c("Albania", "Andorra", "Armenia", "Austria", "Azerbaijan",
                                      "Belarus", "Belgium", "Bosnia and Herzegovina", "Bulgaria",
                                      "Croatia", "Cyprus", "Czechia","Denmark","Estonia","Finland", 
                                      "France","Georgia", "Germany", "Greece","Hungary","Iceland", 
                                      "Ireland", "Italy","Kosovo", "Latvia","Liechtenstein", 
                                      "Lithuania", "Luxembourg","Malta","Moldova","Monaco","Montenegro",
                                      "Macedonia", "Netherlands","Norway","Poland","Portugal","Romania",
                                      "San Marino","Serbia","Slovakia","Slovenia","Spain",
                                      "Sweden","Switzerland","Turkey","Ukraine","UK","Vatican"))

ggplot() +  
  geom_tile(data=priority_df, aes(x=x, y=y, fill=value), alpha=0.8) + 
  geom_polygon(data=europe, aes(x=long,y=lat,group=group),
               fill=NA, color="grey20", size=0.25) +
#  scale_fill_gradient2(low = 'blue3', high = "red4")+
  scale_fill_viridis(option = "H") +
#  coord_fixed(1.3)+
  theme_classic() +
  theme(legend.position="bottom") +
  theme(legend.key.width=unit(1.2, "cm"))+
  xlim(-30,70)+
  ylim(25,90)+
  xlab('Longitude')+
  ylab('Latitude')+
  labs(fill="Priority") 

ggsave('ebba2_p.a_zonation.png', dpi = 500)





#haibitat specific analysis----
ebba2.splist = sub('.tif$',"",list.files('formal.analysis2/abundance/input')[1:439])
#head(splist.native)
habitat = unique(na.omit(splist.native$Main.habitat))
splist.native$Scientific.name = sub(" ", "_", splist.native$Scientific.name)

for (i in 1:length(habitat)){
zonation.feature = splist.native[splist.native$Main.habitat == habitat[i] & is.na(splist.native$Main.habitat)==FALSE,]
zonation.feature = zonation.feature[zonation.feature$Scientific.name %in% ebba2.splist,c('Scientific.name','IUCN')]
zonation.feature$filename = paste('D:/Postdoc-Helsinki/project/conservationPrioritize/zonationEBBA/formal.analysis/abundance/input/',
                                  zonation.feature$Scientific.name, '.tif', sep = '')

write.csv(zonation.feature,paste('formal.analysis/abundance/features_',habitat[i],'.csv', sep = ''))

zonation.feature = zonation.feature[,2:3]
names(zonation.feature) = c("weight", "filename")
write.table(zonation.feature, paste('formal.analysis/abundance/features_',habitat[i],'.txt', sep = ''), append = FALSE, sep = " ", 
            row.names = F, col.names = T)

}



colfunc <- colorRampPalette(c("blue4", "beige", "red4"))
par(mfrow=c(2,4)) #set up the plotting space

for (i in 1:7){
priority = raster(paste("formal.analysis/abundance/output/", habitat[i], "/rankmap.tif", sep =""))
EU = st_read('D:/Postdoc-Helsinki/project/review2/Europe/Europe.shp')
newproj2 = "+proj=laea +lat_0=52 +lon_0=10 +x_0=4321000 +y_0=3210000 +ellps=GRS80 +units=m +no_defs"
EU = st_transform(EU, crs(newproj2))


plot(priority, col = colfunc(100), axes=F, frame=FALSE, main = habitat[i])
box(col = "white")
plot(EU$geometry, fill =NA, add =T, axes=F)

}
