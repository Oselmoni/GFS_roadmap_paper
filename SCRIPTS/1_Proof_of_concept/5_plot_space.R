library(terra)
library(sf)
library(rnaturalearth)
library(glmmTMB)

### Load Data
load('DATA/1_Proof_of_concept/sDATA.rda')
load('DATA/1_Proof_of_concept/sMOD.rda')
load('DATA/1_Proof_of_concept/sAICs.rda')

# folder pointing to esacci data
pathLC = 'DATA/ESACCI_LANDCOVER/'


## load land polygons
land = ne_countries()

### Function to plots specific pop to landcover changes
getLandcover = function(lon, lat, main='', Y, d, pr=1) {
  
  
  ## Set colorscales for LC classes 
  LC_classes = list('cropland'=list(c(10,11,12,20,30),'#FFFF7D'),
                    'mosaic'=list(c(40,100,110),'#E0EF7A'),
                    'broadleaved_ever'=list(c(50),'#296218'),
                    'broadleaved_deci'=list(c(60,61,62),'#479E2C'),
                    'needle_ever'=list(c(70,71,72),'#163B0B'),
                    'needle_deci'=list(c(80,81,82),'#386319'),
                    'mixed_forest'=list(c(90),'#7A8327'),
                    'shrubland'=list(c(120,121,122),'#8F6620'),
                    'grassland'=list(c(130),'#F4B750'),
                    'lichens'=list(c(140),'pink'),
                    'sparse'=list(c(150,151,152,153),'#FCECB6'),
                    'tree_flooded_fresh'=list(c(160),'#33765D'),
                    'tree_flooded_salt'=list(c(170),'#42947A'),
                    'shrub_flooded'=list(c(180),'#64D98B'),
                    'urban'=list(c(190),'#B32C19'),
                    'bare'=list(c(200,201,202),'#FDF5DA'),
                    'water'=list(c(210),'#1B45C0'),
                    'snow_ice'=list(c(220),'#FFFFFF'))
  
  
  ## Set colors
  LCCOLS = unlist(lapply(LC_classes, function(x) {
    lc_col = rep(x[[2]], length(x[[1]]))
    names(lc_col) = x[[1]]
    return(lc_col)
  }))
  names(LCCOLS) = gsub('.*\\.(.*)','\\1',names(LCCOLS))
  
  ## Retrieve landcover layer of interest
 
  # load all layers
  ESACCI = rast(list.files(pathLC ,full.names = T))
  names(ESACCI) = 1992:2022
  
  # get layer for y of interest
  R = ESACCI[[as.character(Y)]]
  
  # create buffer
  points_sf = st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326)
  buffers_sf = st_buffer(points_sf, dist = d)
  
  # set plot area bounding box, based on plot ratio parameter
  bbox_buffer = ext(buffers_sf)
  bbox = c(bbox_buffer[1]-((bbox_buffer[2]-bbox_buffer[1])/2)*pr,
           bbox_buffer[2]+((bbox_buffer[2]-bbox_buffer[1])/2)*pr,
           bbox_buffer[3]-((bbox_buffer[4]-bbox_buffer[3])/2)*pr,
           bbox_buffer[4]+((bbox_buffer[4]-bbox_buffer[3])/2)*pr)
  
  # crop around coordinates
  R = crop(R, bbox)
  
  # set colorscale
  coltab(R) = data.frame('values'=names(LCCOLS),'cols'=LCCOLS)
  
  # plot landcover
  plot(R, axes=F)
  
  table(R[])
  
  # add point of pop
  points(lon, lat , pc='x', col='black')
  
  # create a white area around buffer
  rect = st_as_sfc(st_bbox(c(xmin = par('usr')[1], ymin = par('usr')[3], xmax = par('usr')[2], ymax = par('usr')[4]),
                           crs = st_crs(buffers_sf)))
  outside_area = st_difference(rect,  buffers_sf)
  plot(outside_area, add=T, col=adjustcolor('white',0.6))
  #box()
  
  # add box
  rect(ext(R)[1], ext(R)[3], ext(R)[2], ext(R)[4], lwd=2)
  
  # add scalebar
  sbar(d = d/1000, below = 'km', halo = F, xy = c(ext(R)[1]+(diff(ext(R)[1:2])*0.05), mean(ext(R)[3])+(diff(ext(R)[3:4])*0.15)))
  
  # add title
  text(mean(ext(R)[1:2]), mean(ext(R)[4])-(diff(ext(R)[3:4])*0.1), main, cex=1.25) 
  
  
}

### Set Colorscale by class
COLCL = c('Amphibia'=c('blue4'),
          'Reptilia'=c('green4'),
          'Mammalia'=c('red4'),
          'Aves'=c('orange'))


### Extract Effect by family
SUM = summary(MOD) # extract main effects
RE=ranef(MOD) # extract random effects


# find taxonomic group that could serve as good example to show association (low effect of co-variates)
TX_META = data.frame('N'=by(sDATA, sDATA$Species, nrow))

TX_META$geoD_sd = by(as.numeric(sDATA$geoD), sDATA$Species, sd)[rownames(TX_META)]
TX_META$mY_sd = by(as.numeric(sDATA$mY), sDATA$Species, sd)[rownames(TX_META)]
TX_META$dH50_sd = by(as.numeric(sDATA$dH50), sDATA$Species, sd)[rownames(TX_META)]
TX_META$N_study = by(paste0(sDATA$Citation,sDATA$Units), sDATA$Species, function(x) {length(unique(x))})[rownames(TX_META)]
TX_META$Class = by(sDATA$Class, sDATA$Species, unique)[rownames(TX_META)]

## Select one species with a few dozen obs, relatively low variation in geographic distance and years, and a wide range of dh50 
data = sDATA[sDATA$Species=='Equus zebra',]


### Plot overall effect
effect_dh50 = ggeffect(MOD, 'dH50 [n=100]')
pres = residualize_over_grid(effect_dh50, MOD)


pdf('FIGURES/1_Proof_of_concept/space_fig.pdf', width =4, height = 6 )

{
  layout(mat=matrix(c(1,1,1,9,
                      1,1,1,1,
                      1,1,1,1,
                      2,2,2,2,
                      2,2,2,2,
                      3,4,5,6,
                      3,4,5,6,
                      10,7,8,8), ncol=4, byrow=T))


  

  
  ## PLOT OVERALL EFFECT
  par(mar=c(3,3,2,1))
  plot(pres, col=adjustcolor(COLCL[sDATA$Class],0.1), pch=16, ylim=quantile(pres$predicted, c(0.1,0.99)), axes=F, cex=0.75)
  lines(effect_dh50$x, effect_dh50$predicted, lwd=3)
  polygon(c(effect_dh50$x,rev(effect_dh50$x)), c(effect_dh50$conf.low,rev(effect_dh50$conf.high)), border=NA, col=adjustcolor(1, 0.3))
  axis(1, at = seq(par('usr')[1], par('usr')[2], length.out=4), labels = signif( seq(par('usr')[1], par('usr')[2], length.out=4), 2))
  axis(2, at = seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif( seq(par('usr')[3], par('usr')[4], length.out=4), 2))
  title(xlab='LC Habitat distance (50 km)', ylab='log(∆POP)', line=2)
  title(main='A) Population change by Land Cover change', adj=0)
  
  
  ## PLOT RAW DATA FOR ONE SPECIES : Equus zebra
  par(mar=c(3,3,2,1))

  plot(data$dH50, data$LNR, col=adjustcolor(1, 0.5), pch=16, axes=F, xlab='', ylab='', cex=2)
  axis(1, at = seq(par('usr')[1], par('usr')[2], length.out=4), labels = signif( seq(par('usr')[1], par('usr')[2], length.out=4), 2))
  axis(2, at = seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif( seq(par('usr')[3], par('usr')[4], length.out=4), 2))
  title(xlab='LC Habitat distance', ylab='log(∆POP)', line=2)
  title(main='B) Effect in Equus zebra', adj=0)
  
  
  ## PLOT RAW DATA FOR ONE POP (one with low difference, one with large)

  ## check pop data
  data = data[order(data$dH50, decreasing = T),] # sort pops by ∆ pop 


  ### low difference
  dataI = data['83778381',] 
  dataI
  par(mar=c(0.5,3,1,0))
  getLandcover(lon=dataI$LON1,
               lat=dataI$LAT1,
               main = 'Equus zebra, 1998, 17 ind',
               Y=  as.numeric(substr(dataI$Yr,2,5)),
               d=50000, pr = 0.5)
  
  par(mar=c(0.5,0,1,3))
  getLandcover(lon=dataI$LON2,
               lat=dataI$LAT2,
               main = 'Equus zebra, 1998, 23 ind',
               Y=  as.numeric(substr(dataI$Yr,2,5)),
               d=50000, pr = 0.5)
  
  
  ### high difference
  dataI = data['83788375',]
  dataI
  par(mar=c(0.5,3,1,0))
  getLandcover(lon=dataI$LON1,
               lat=dataI$LAT1,
               main = 'Equus zebra, 1998, 7 inds',
               Y=  as.numeric(substr(dataI$Yr,2,5)),
               d=50000, pr = 0.5)
  
  par(mar=c(0.5,0,1,3))
  getLandcover(lon=dataI$LON2,
               lat=dataI$LAT2,
               main = 'Equus zebra, 1998, 250 ind',
               Y=  as.numeric(substr(dataI$Yr,2,5)),
               d=50000, pr = 0.5)
  

  ## Plot local map
  dataI = data[c('83778381','83788375'),]
  par(mar=c(0,0,0,0))
  plot(NA, xlim=mean(dataI$LON)+c(-5,+5), ylim=mean(dataI$LAT)+c(-5,+5), axes=F)
  plot(land, add=T, col='grey', border='grey')
  box()
  text(dataI$LON1[1], dataI$LAT1[1], 'x', cex=2, col='red')
  text(dataI$LON2[1], dataI$LAT2[1], 'x', cex=2, col='red')
  text(dataI$LON1[2], dataI$LAT1[2], 'x', cex=2, col='yellow')
  text(dataI$LON2[2], dataI$LAT2[2], 'x', cex=2, col='yellow')
  sbar(100, xy = c(par('usr')[1]+0.5, par('usr')[3]+0.5))
  
  ## PLOT GLOBAL POSITION OF POP
  ## Convert land and points to EE projection
  land_ee <- st_transform(land, crs = 8857)
  
  rect_ee = st_transform(st_as_sfc(st_bbox(c(xmin = mean(dataI$LON)-5, ymin = mean(dataI$LAT)-5, xmax = mean(dataI$LON)+5, ymax = mean(dataI$LAT)+5),
                           crs = 4326)), crs = 8857)
  
  
  par(mar=c(0,0,0,0))
  plot(NA, xlim=ext(land_ee)[1:2], ylim=ext(land_ee)[3:4], axes=F)
  plot(land_ee, add=T, col='grey', border='grey')
  box()
  plot(rect_ee, add=T)
 
  
  ## PLOT ∆AIC
  par(mar=c(1,3,2,0.5))
  dAIC = (AICs[(length(AICs)-6):length(AICs)])
  dAIC = dAIC-dAIC[1]
  
  plot(1:7, dAIC, pch=16, axes=F, cex=1)
  axis(1, at = 1:7, labels = c('null','+1km','+10km','+50km','+1km*tx','+10km*tx','+50km*tx'), las=2)
  axis(2, at = range(dAIC), labels = round(range(dAIC)), las=2)
  title(ylab='dAIC', line=2)
  
  
}

dev.off()





