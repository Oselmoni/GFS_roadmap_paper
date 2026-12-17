library(foreach)
library(doParallel)
library(sf)
library(ape)

### Load LPI
LP = read.csv('DATA/LPDATA/LPD_2024_public.csv')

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


## Load habitat data
load('DATA/1_Proof_of_concept/HABITATS.rda')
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

lc_dictionary = rep(names(LC_classes), lapply(LC_classes, length))
names(lc_dictionary) = as.character(unlist(LC_classes))

# 
# 
# #setup parallel backend to use many processors
# cores_to_use = 7
# cl <- makeCluster(cores_to_use)
# registerDoParallel(cl)
# 
# ## Retrieve ∆ POP and ∆ Habitat for every pop
# DELTA = foreach(i=unique(LP$Binomial), .combine = rbind) %dopar% {
#   library(sf)
#   # i=unique(LP$Binomial)[15]
#   # lp =  LP[LP$Binomial=='Catreus_wallichii',]
# 
#   lp =  LP[LP$Binomial==i,]
# 
#   if (nrow(lp)>2) {
# 
#   # prepare output container
#   OUT=data.frame()
# 
# 
#   # subset to years of interest
#   Ns= lp[,paste0('X',1992:2020),drop=F]
#   Ns[Ns=='NULL'] = NA
#   Ns = apply(Ns, 2, as.numeric)
#   rownames(Ns) = rownames(lp)
# 
#   # Remove pops withtout measurment between 1992-2020
#   Ns = Ns[apply(Ns,1,function(x) {sum(is.na(x))/length(x)})!=1,]
#   lp = lp[rownames(Ns),,drop=F]
# 
#   # Compare pops measure from the same study, using the same unit
#   unitXstudy = as.numeric(as.factor(paste0(lp$Units,'_',lp$Citation)))
# 
#   if (nrow(lp)>2) {
# 
#   for (US in unique(unitXstudy)) { # for every unit x study combo
# 
#       lps = lp[unitXstudy==US,]  # get pop measured with this method
#       Nss = Ns[rownames(lps),]
# 
# 
#       # calculate all the ∆POP between all populations  (same year)
#       D_pops=data.frame()
# 
#       for (y in colnames(Nss)) {
# 
#         D_y = as.vector(dist(Nss[,y])) # calculte distance per year across all pops
#         pairs_id =   combn(rownames(Nss),2)  # get pairs ids
# 
#         D_pops = rbind(D_pops, data.frame('pop1'=pairs_id[1,], 'pop2'=pairs_id[2,], 'D_pop'=D_y, 'Yr'=y, 'N1'=as.numeric(lp[pairs_id[1,],y]), 'N2'=as.numeric(lp[pairs_id[2,],y])))
# 
#       }
# 
#       # remove missing distances
#       D_pops = na.omit(D_pops)
# 
#       if (nrow(D_pops)>=2) {
# 
#         # For every pair, keep only latest year of comparison
#         Pairs = do.call(rbind, by(D_pops, paste0(D_pops$pop1,D_pops$pop2), function(x) {
# 
#           x = x[order(x$Yr,decreasing = T),,drop=F]
#           return(x[1,])
#         }))
# 
# 
#         # add metadata
#         Pairs$Citation = unique(lps$Citation)
#         Pairs$Units = unique(lps$Units)
#         Pairs$Region = unique(lps$Region)
#         Pairs$Class = unique(lps$Class)
#         Pairs$Order = unique(lps$Order)
#         Pairs$Family = unique(lps$Family)
#         Pairs$Genus = unique(lps$Genus)
#         Pairs$Species = unique(lps$Species)
# 
# 
#         Pairs$LON1 = lps[Pairs$pop1,'Longitude']
#         Pairs$LAT1 = lps[Pairs$pop1,'Latitude']
# 
#         Pairs$LON2 = lps[Pairs$pop2,'Longitude']
#         Pairs$LAT2 = lps[Pairs$pop2,'Latitude']
# 
# 
#         ### Get geograpfic distance and habitat difference for every pair
#         for (p in 1:nrow(Pairs)) {
# 
#           ## Calculate geographic distance between pops
#           lon = unlist(Pairs[p,c('LON1','LON2'),drop=T])
#           lat = unlist(Pairs[p,c('LAT1','LAT2'),drop=T])
#           points_sf <- st_as_sf(data.frame(lon,lat), coords = c("lon","lat"), crs = 4326)
#           Pairs[p,'D'] = as.dist(st_distance(points_sf))[1]/1000
# 
#           for (d in c(1000,10000,50000)) {
# 
#             h1 = HABITATS[paste0(Pairs$pop1[p],'_d',d,'_',Pairs$Yr[p]),,drop=T]
#             h2 = HABITATS[paste0(Pairs$pop2[p],'_d',d,'_',Pairs$Yr[p]),,drop=T]
# 
#             ### Group in broader classes
#             h1 = as.numeric(unlist(by(unlist(h1), lc_dictionary[names(h1)], sum)))
#             h2 = as.numeric(unlist(by(unlist(h2), lc_dictionary[names(h2)], sum)))
# 
#             ### Use canberra distance to evaluate habitat distance between sites (scales more evenly the when many small classes change vs. one major class changes
#             Pairs[p,paste0('d',d)] = as.numeric(dist(rbind(h1,h2), method = 'canberra'))
#           }
#         }
# 
#         OUT = rbind(OUT, Pairs)
# 
#               }
#   }
# 
#   # return output
#   return(OUT)
#   }
#  }
# }
# 
# 
# # stop multicpu
# stopCluster(cl)
# 
# # process output
# sDATA=DELTA
# 
# 
# # Calculate relative ratio between pops
# sDATA$NR = apply(sDATA, 1, function(x) {
# 
#   NS = as.numeric(c(x[c('N1','N2')])) # get Ns
# 
#   lN = min(NS) # get minimal N
#   hN = max(NS) # get maximal N
# 
#   return(1-(lN/hN)) # compute relative ratio
# 
# 
# } )
# 
# 
# 
# # Set ratio to log scale
# sDATA$NR[sDATA$NR==0] = 0.001 # set 0 to very low values to avoid NA
# sDATA$NR[sDATA$NR==1] = 0.999 # set 0 to very low values to avoid NA
# sDATA$LNR = car::logit(sDATA$NR)
# 
# hist(sDATA$LNR)
# 
# ## scale distances
# sDATA$dH1 = scale(sDATA$d1000)
# sDATA$dH10 = scale(sDATA$d10000)
# sDATA$dH50 = scale(sDATA$d50000)
# sDATA$geoD = scale(sDATA$D)
# 
# ## add years
# sDATA$mY = scale((as.numeric(substr(sDATA$Yr, 2,5)) + as.numeric(substr(sDATA$Yr, 2,5)) )/2)
# 
# # Simplify citations
# sDATA$Study = paste0('study_',as.numeric(as.factor(sDATA$Citation)))
# 
# # Correct species nomenclature
# sDATA$Species = paste0(sDATA$Genus,' ',sDATA$Species)
# 
# # Randomly shuffle pop
# set.seed(0);sDATA[,c('pop1','pop2')] = t(apply(sDATA[,c('pop1','pop2')],1, sample))
# 
# # Calculate mean coordinate of every pair of sites
# sDATA$LON = (sDATA$LON1 + sDATA$LON2)/2
# sDATA$LAT = (sDATA$LAT1 + sDATA$LAT2)/2
# 
# # Remove pairs without comparison
# sDATA = sDATA[is.na(sDATA$LNR)==F,]
# 
# save(sDATA, file='DATA/1_Proof_of_concept/sDATA.rda')
load('DATA/1_Proof_of_concept/sDATA.rda')


### Build null model

#build model
library(glmmTMB)
library(ggeffects)

MODS = list(   'pop' = 'LNR ~ (1 | pop1 + pop2)', # control for population identity
               'pop+study' = 'LNR ~ (1 | pop1 + pop2) + (1 | Study)', # control for study
               'pop+study+region' = 'LNR ~ (1 | pop1 + pop2) + (1 | Study) + (1 | Region)', # control for study
               'pop+study+species' = 'LNR ~ (1 | pop1 + pop2) + (1 | Study)  + (1 | Species)', # control for species 
                'pop+study+species+geoD' = 'LNR ~ geoD + (1 | pop1 + pop2) + (1 | Study) + (1 | Species)', # control for geographic distance between pairs 
                'pop+study+species+geoD+year' = 'LNR ~ geoD + mY + (1 | pop1 + pop2) + (1 | Study) + (1 | Species)', # control for year effect
                'pop+study+species+geoD+year+habitat1k' = 'LNR ~ geoD + mY + dH1 + (1 | pop1 + pop2) + (1 | Study) + (1 | Species)', # add habitat effect (1km)
                'pop+study+species+geoD+year+habitat10k' = 'LNR ~ geoD + mY + dH10 + (1 | pop1 + pop2) + (1 | Study) + (1 | Species)', # add habitat effect (10km)
                'pop+study+species+geoD+year+habitat50k' = 'LNR ~ geoD + mY + dH50 + (1 | pop1 + pop2) + (1 | Study) + (1 | Species)', # add habitat effect (10km)
               'pop+study+species+geoD+year+habitat1k*tx' = 'LNR ~ geoD + mY + dH1 + (1 | pop1 + pop2) + (1 | Study) + (dH1 | Family)', # add habitat effect (1km) x Family
               'pop+study+species+geoD+year+habitat10k*tx' = 'LNR ~ geoD + mY + dH10 + (1 | pop1 + pop2) + (1 | Study) + (dH10 | Family)', # add habitat effect (10km) x Family
               'pop+study+species+geoD+year+habitat50k*tx' = 'LNR ~ geoD + mY + dH50 + (1 | pop1 + pop2) + (1 | Study) + (dH50 | Family)' # add habitat effect (10km) x Family
               
)
                
                

### Test alternative models 
cores_to_use = 7
cl <- makeCluster(cores_to_use)
registerDoParallel(cl)

set.seed(0);AICs = foreach(i=1:10, .combine = rbind) %dopar% { # do 10 replicates to check effect of randomly assigning populations to pop1 and pop2
  
  library(glmmTMB)
  
  # Randomly shuffle pop 
  data = sDATA
  data[,c('pop1','pop2')] = t(apply(data[,c('pop1','pop2')],1, sample))
  
  AIC = c()
  for (m in names(MODS)) {

         print(m)
         aic = summary(glmmTMB( as.formula(MODS[[m]]) ,  data = data))$AIC[1]
         AIC[m] = aic
  }
  
  return(AIC)
}
stopCluster(cl)

## Compare models
boxplot(AICs)

## Check media AIC values
AICs = apply(AICs, 2, median, na.rm=T)

### Final model
MOD = glmmTMB( as.formula(MODS$`pop+study+species+geoD+year+habitat50k`),  data = sDATA)

# Check effects
summary(MOD)

### Save for making figures
save(MOD, file='DATA/1_Proof_of_concept/sMOD.rda')
save(AICs, file='DATA/1_Proof_of_concept/sAICs.rda')


## Double check that spatial correlation is not an issue: 
res = resid(MOD) # extract residuals
mRES = as.numeric(by(res, paste0(sDATA$LON, sDATA$LAT), mean))  # average residuals by site
mLON = as.numeric(by(sDATA$LON, paste0(sDATA$LON, sDATA$LAT), mean)) # get mean longitude per site 
mLAT = as.numeric(by(sDATA$LAT, paste0(sDATA$LON, sDATA$LAT), mean)) # get mean latituude per site
plot(mLON, mLAT, col=colorRampPalette(c('blue','red','yellow'))(10)[cut(mRES, 10)], pch=16) # visualize spatial distribution of residuals
sites_dist = as.dist(st_distance(st_as_sf(data.frame(mLON,mLAT), coords = c("mLON","mLAT"), crs = 4326))/1000) # calcualte distance between sites in km
Moran.I(mRES, as.matrix(sites_dist), alternative = "greater", scaled = T) # run spatial autocorrelation test on residuals
