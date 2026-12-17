library(terra)
library(sf)
library(foreach)
library(doParallel)

# Load living planet data
LP = read.csv('DATA/LPDATA/LPD_2024_public.csv')

# folder pointing to esacci data
pathLC = 'DATA/ESACCI_LANDCOVER/'

## Retain only terrestrial species
LP = LP[LP$System=='Terrestrial',]


## Retain only pop with specific location
LP = LP[LP$Specific_location==1,]

## Check coordintates, consider precise if at least 2 decimal degrees 
precise_coord = unlist(lapply(strsplit(as.character(LP$Longitude),'\\.'), function(x) {
  
  if (length(x)==1) {return(F)}
  
  if (nchar(x[[2]])==1) {return(F)}
  
  return(T)
}
))
LP = LP[precise_coord==1,]
LP$ID = rownames(LP)


## Check for records with same coord, species, study and unit --> if there are, calculate mean N 
PopsIDs = paste0(LP$Binomial,LP$Longitude,LP$Latitude,LP$Citation,LP$Units)

LP = do.call(rbind, by(LP, PopsIDs, function(lp) {
  
  #  lp = LP[PopsIDs=='Anolis_limifrons-79.848069.15472',]
  
  if (nrow(lp)==1) {return(lp)
    
  } else {
    
    NS = lp[,paste0('X',1992:2020)]
    
    mNS = apply(NS, 2, function(x) {mean(as.numeric(x), na.rm=T)})
    
    out = lp[1,]
    
    out[paste0('X',1992:2020)] = mNS
    
    return(out)
  }
})
)
rownames(LP) = LP$ID


### Now characterize habitat using ESACCI LC

# load all layers
ESACCI = rast(list.files(pathLC, full.names = T))
names(ESACCI) = 1992:2022


## get list of all landcover classes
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

LCU = (unlist(LC_classes))


#setup parallel backend to use many processors
cores_to_use = 7
cl <- makeCluster(cores_to_use) 
registerDoParallel(cl)


# for every POP, find habitat composition from 1 km, 10km, 50, 100 km
HABITATS = foreach(i=1:nrow(LP), .combine = rbind) %dopar% {
  
  #for (i in 1:nrow(DATA)) {
  library(sf);library(terra)
 
  #print(i/nrow(DATA))
  # load all layers
  ESACCI = rast(list.files('~/bon-in-a-box-pipelines/userdata/gfs_layers/esacci_lc/', full.names = T))
  names(ESACCI) = paste0('X',1992:2022)
  
  
  ## get coords
  lon = LP$Longitude[i]
  lat = LP$Latitude[i]
  
  ## get years of interest
  YRS = LP[i,paste0('X',1992:2020),drop=F]
  YRS = YRS[,YRS!='NULL',drop=F]
  
  if (ncol(YRS)>0) {
    
    # create buffers
    points_sf = st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326)
    
    # for 3 buffers
    OUT = data.frame()
    
    for (d in c(1000,10000,50000)) {
      
      # create buffer
      buffers_sf = st_buffer(points_sf, dist = d)
      
      # extract pixels
      pix = terra::extract(ESACCI[[colnames(YRS)]], buffers_sf)[,-1,drop=F]

      table_pix = apply(pix,2,function(x) {
        table(x)[as.character(LCU)]
      })
      
      rownames(table_pix) = LCU
      table_pix[is.na(table_pix)] = 0
      table_pix = t(table_pix)
      
      rownames(table_pix) = paste0(rownames(LP)[i],'_d',d,'_',colnames(YRS))
      
      OUT = rbind(OUT, table_pix)
      
    }
    
    return(OUT)
    
  }
}

stopCluster(cl)

save(HABITATS, file='DATA/1_Proof_of_concept/HABITATS.rda')


