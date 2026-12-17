library(terra)
library(sf)
library(rnaturalearth)
library(glmmTMB)
library(ggeffects)

### Load Data
load('DATA/1_Proof_of_concept/tDATA.rda')
load('DATA/1_Proof_of_concept/tMOD.rda')
load('DATA/1_Proof_of_concept/tAICs.rda')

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
                    'lichens'=list(c(140),'#F9DDD4'),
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
  ESACCI = rast(list.files(pathLC, full.names = T))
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



# get summed random effect + main effect for every species
REfam = (RE$cond$Family)
rownames(REfam) = rownames(RE$cond$Family)

# Create a container for family to class:order dictionary
fam_to_class = unique(paste0(tDATA$Class,':',tDATA$Order,'__',tDATA$Family))
cl = unlist(lapply(strsplit(fam_to_class, '__'), function(x) {return(x[1])}))
fam = unlist(lapply(strsplit(fam_to_class, '__'), function(x) {return(x[2])}))
names(cl) = fam


# create a dataframe with effects by class and order
REfam$cl.or = cl[rownames(REfam)]

REfam$cl = gsub('(.*)\\:.*','\\1',REfam$cl.or)
REfam$or = gsub('.*\\:(.*)','\\1',REfam$cl.or)

# Get N per family
REfam$N = by(tDATA, tDATA$Family, nrow)[rownames(REfam)]
REfam$N_studies = by(tDATA$Citation, tDATA$Family, function(x) {length(unique(x))})[rownames(REfam)]



### Plot overall effect
effect_dh1 = ggeffect(MOD, 'dH1 [n=100]')
pres = residualize_over_grid(effect_dh1, MOD)

pdf('FIGURES/1_Proof_of_concept/time_fig.pdf', width =4, height = 8 )

{
layout(mat=matrix(c(1,1,1,9,
                    1,1,1,1,
                    1,1,1,1,
                    2,2,2,2,
                    2,2,2,2,
                    2,2,2,2,
                    3,3,3,3,
                    3,3,3,3,
                    4,5,6,7,
                    4,5,6,7,
                    10,8,8,10), ncol=4, byrow=T))



## PLOT OVERALL EFFECT
par(mar=c(3,3,2,1))
plot(pres, col=adjustcolor(COLCL[tDATA$Class],0.2), pch=16, ylim=quantile(pres$predicted, c(0.01,0.99)), axes=F, cex=0.75)
lines(effect_dh1$x, effect_dh1$predicted, lwd=3)
polygon(c(effect_dh1$x,rev(effect_dh1$x)), c(effect_dh1$conf.low,rev(effect_dh1$conf.high)), border=NA, col=adjustcolor(1, 0.3))
axis(1, at = seq(par('usr')[1], par('usr')[2], length.out=4), labels = signif( seq(par('usr')[1], par('usr')[2], length.out=4), 2))
axis(2, at = seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif( seq(par('usr')[3], par('usr')[4], length.out=4), 2))
title(xlab='LC Habitat distance (1 km)', ylab='log(∆POP)', line=2)
title(main='A) Population change by Land Cover change', adj=0)

## PLOT EFFECT BY CLASS
REfam$totalE = SUM$coefficients$cond['dH1',1] + REfam$dH1
par(mar=c(3,3,2,1))
xlab=c()

boxplot(REfam$totalE~REfam$cl, col=COLCL[sort(unique(REfam$cl))], pch=NA, axes=F,xlab='', ylab='')
abline(h=0, lty=2)

co=0
for (cl in sort(unique(REfam$cl))) {

    co=co+1  
    # get list of families in class
    famlist = rownames(REfam[REfam$cl==cl,])
    points(rep(co, length(famlist)), REfam[famlist,'dH1']+SUM$coefficients$cond['dH1',1], col=adjustcolor(COLCL[cl], 0.2), pch=16, cex=2)
    
 
    # add to class labels
    xlab=c(xlab, cl)
    
  }

axis(1, at=1:length(xlab), labels = xlab, las=1)
axis(2, at = seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif( seq(par('usr')[3], par('usr')[4], length.out=4), 2))
title(ylab='log(∆Pop) / LC Habitat distance', line=2)
title(main='B) Effect by taxonomic class', adj=0)

REfam[order(REfam$dH1, decreasing = T),]

## PLOT RAW DATA FOR ONE FAMILY : Scolopacidae
par(mar=c(3,3,2,1))
data=tDATA[tDATA$Family=='Scolopacidae',]

plot(data$dH1, data$LdN, col=adjustcolor(1, 0.5), pch=16, axes=F, xlab='', ylab='', cex=2)
axis(1, at = seq(par('usr')[1], par('usr')[2], length.out=4), labels = signif( seq(par('usr')[1], par('usr')[2], length.out=4), 2))
axis(2, at = seq(par('usr')[3], par('usr')[4], length.out=4), labels = signif( seq(par('usr')[3], par('usr')[4], length.out=4), 2))
title(xlab='LC Habitat distance', ylab='log(∆POP)', line=2)
title(main='C) Effect in Scolopacidae populations', adj=0)



## PLOT RAW DATA FOR ONE POP

## check pop data
data = data[order(data$dH1),] # sort pops by ∆ pop 
head(data)
tail(data)
dataI = data['392',] # first pop: smallest change
dataI
par(mar=c(0.5,3,1,0))
getLandcover(lon=dataI$Longitude,
             lat=dataI$Latitude,
             main = 'Numenius arquata, 1992, 20 pairs',
             Y=  as.numeric(substr(dataI$y1,2,5)),
             d=1000, pr = 0.5)

par(mar=c(0.5,0,1,3))
getLandcover(lon=dataI$Longitude,
             lat=dataI$Latitude,
             main = 'Numenius arquata, 2000, 19 pairs',
             Y=  as.numeric(substr(dataI$y2,2,5)),
             d=1000, pr = 0.5)


## check pop data
dataI = data['7445',] # first pop: smallest change
dataI
par(mar=c(0.5,3,1,0))
getLandcover(lon=dataI$Longitude,
             lat=dataI$Latitude,
             main = 'Calidris alpina, 1995, 55 pairs',
             Y=  as.numeric(substr(dataI$y1,2,5)),
             d=1000, pr = 0.5)

par(mar=c(0.5,0,1,3))
getLandcover(lon=dataI$Longitude,
             lat=dataI$Latitude,
             main = 'Calidris alpina, 2008, 5.5 pairs',
             Y=  as.numeric(substr(dataI$y2,2,5)),
             d=1000, pr = 0.5)



## PLOT GLOBAL POSITION OF POP
## Convert land and points to EE projection
dataI = data[c('392', '7445'),]
land_ee <- st_transform(land, crs = 8857)
points_ee = st_transform(st_as_sf(dataI, coords = c('Longitude','Latitude'),crs = 4326), crs = 8857)


par(mar=c(0,0,0,0))
plot(NA, xlim=ext(land_ee)[1:2], ylim=ext(land_ee)[3:4], axes=F)
plot(land_ee, add=T, col='grey', border='grey')
text(points_ee, add=T, 'x')
box()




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














