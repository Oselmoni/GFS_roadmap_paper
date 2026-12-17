library(terra)
library(sf)
library(rnaturalearth)

### Loaad land polygons
land = ne_countries(scale='large')

### Load landcover classes
pathLC = 'DATA/ESACCI_LANDCOVER/'

# load all layers
ESACCI = rast(list.files(pathLC, full.names = T))
names(ESACCI) = 1992:2022

LC_classes = list('missing'=c(0),
                  'cropland'=c(10,11,12,20,30),
                  'mosaic'=c(40,100,110),
                  'broadleaved'=c(50,60,61,62),
                  'needle_ever'=c(70,71,72),
                  'needle_deci'=c(80,81,82),
                  'mixed_forest'=c(90),
                  'shrubland'=c(120,121,122),
                  'grassland'=c(130),
                  'lichens'=c(140),
                  'sparse'=c(150,151,152,153),
                  'tree_flooded_fresh'=c(160),
                  'tree_flooded_salt'=c(170),
                  'shrub_flooded'=c(180),
                  'urban'=c(190),
                  'bare'=c(200,201,202),
                  'water'=c(210),
                  'snow_ice'=c(220))

lc_dictionary = rep(names(LC_classes), lapply(LC_classes, length))
names(lc_dictionary) = as.character(unlist(LC_classes))


### Load Persa observations in Mexico
buffer = read_sf('DATA/2_Case_studies//Pcinerascens_Observations4326.shp')

# get land cover data for baseline year (2017), and extract land cover composition 
R1 = crop(ESACCI[['2017']], c(ext(buffer)[1]-1,ext(buffer)[2]+1,ext(buffer)[3]-1,ext(buffer)[4]+1))
R1_ext = extract(R1, buffer)
plot(R1)

# extract area of every pixel
pixel_areas = mean(extract(cellSize(R1, unit='km'), buffer)[,2], na.rm=T)

## Check which classes are most common 
LC_classes_table= table(R1_ext[,2])*pixel_areas
LC_classes_table_names = lc_dictionary[names(LC_classes_table)]
LC_classes_table_merged = by(as.numeric(LC_classes_table), LC_classes_table_names, sum)

barplot(LC_classes_table_merged, las=2) # Check which classes are most common 
## Set habitat classes
habitat_classes=c('broadleaved','mixed_forest')


### For every year during the period, monitor habitat change across the different pops 
HABITAT=data.frame()

for (y in as.character(2017:2020)) {
  
  Ri = ESACCI[[y]]
  
  ## For time point one: extract landcover composition
  Ri_ext = extract(Ri, buffer)
  
  Ri_ext_classes_count = by(Ri_ext[,2], Ri_ext[,1], function(x) {
    
    sum(x%in%unlist(LC_classes[habitat_classes]))
    
  })
  
  HABITAT[1:length(Ri_ext_classes_count),y] = as.numeric(Ri_ext_classes_count)*pixel_areas
  
  
}


#####
######## Make figures
#####

pdf(file = 'FIGURES/2_Case_studies/avocado.pdf', width = 7, height = 2)

{
  layout(matrix(c(1,2,3,4,
                  1,2,3,4), nrow=2, byrow=T))
  
  ### Set colors of pop
  COLPOPS = c('darkred','blue1','green4','orange','purple')
  
  ### Map of study area
  ###
  ###
  R2 = crop(ESACCI[['2020']], ext(R1))
  
  # Create raster of habitat presence/absence
  R1_habitat = R1%in%unlist(LC_classes[habitat_classes])
  R2_habitat = R2%in%unlist(LC_classes[habitat_classes])
  
  # calcualte change of habitat over time
  deltaR = R2_habitat-R1_habitat
  
  ## prepare raster for plot
  plotR = R1_habitat+0
  plotR[deltaR==-1] = -1
  plotR[deltaR==+1] = +2
  
  ## plot raster 
  par(mar=c(1,1,1,1))
  plot(NA, xlim=ext(R1)[1:2], ylim=ext(R1)[3:4], xaxs='i', yaxs='i', axes=F)
  plot(plotR, col=c('red','white','grey90','blue'), legend=F, add=T)
  plot(buffer, add=T, col=NA, border=COLPOPS, lwd=2)
  #text(coords, labels=labs,pos=4, col=COLPOPS)
  plot(land, add=T, col=NA, border='black', lwd=0.25)
  box()
  sbar(d=100)
  
  ### Add plot with landcover classes composition
  par(mar=c(3,5,1,1))
  LC_classes_sorted = sort(LC_classes_table_merged, decreasing = T) # sort LC classes
  LC_classes_sorted = c(LC_classes_sorted[1:4], sum(LC_classes_sorted[5:length(LC_classes_sorted)])) # keep top 4 + sum of remaining
  names(LC_classes_sorted)[5] = 'Others'
  barplot(rev(LC_classes_sorted), xlim=c(0,max(LC_classes_sorted)), las=2, horiz=T, col=c(0,0,0,'grey','grey'), axes=F)
  axis(1, at=seq(par('usr')[1], par('usr')[2], length.out=3), labels = round(seq(par('usr')[1], par('usr')[2], length.out=3),0))
  title(xlab='LC classes area [km2]', line=2)
  

  ### Absolute habitat change
  ###
  par(mar=c(3,3,1,1))
  plot(NA, xlim=c(2017,2020), ylim=c(0,max(HABITAT)), axes=F, xaxs='i', yaxs='i')
  for (i in 1:nrow(HABITAT)) {
    lines(2017:2020, HABITAT[i,], col=COLPOPS[i], lwd=2)
  }
  axis(1, at=seq(par('usr')[1], par('usr')[2], length.out=4), labels = round(seq(par('usr')[1], par('usr')[2], length.out=4)))
  axis(2, at=seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif(seq(par('usr')[3], par('usr')[4], length.out=4),2))
  title(xlab='Years', ylab='Habiat Area [km2]', line=2)
  
  ###
  ### Relative habitat change
  ###
  
  rHABITAT = ((HABITAT/HABITAT[,1])*100)-100
  
  plot(NA, xlim=c(2017,2020), ylim=range(rHABITAT), axes=F, xaxs='i', yaxs='i')
  for (i in 1:nrow(rHABITAT)) {
    lines(2017:2020, rHABITAT[i,], col=COLPOPS[i], lwd=2)
  }
  axis(1, at=seq(par('usr')[1], par('usr')[2], length.out=4), labels = round(seq(par('usr')[1], par('usr')[2], length.out=4)))
  axis(2, at=seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif(seq(par('usr')[3], par('usr')[4], length.out=4),2))
  title(xlab='Years', ylab='Relative change in habitat area [%]', line=2)
  abline(h=0, lty=2)
  
}

dev.off()
 




