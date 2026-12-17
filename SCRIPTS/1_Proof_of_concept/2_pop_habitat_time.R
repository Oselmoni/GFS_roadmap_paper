library(foreach)
library(doParallel)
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

## Load habitat data
load('DATA/1_Proof_of_concept/HABITATS.rda')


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

 

# #setup parallel backend to use many processors
# cores_to_use = 7
# cl <- makeCluster(cores_to_use)
# registerDoParallel(cl)
# 
# ## Retrieve ∆ POP and ∆ Habitat for every pop
# DELTA = foreach(i=1:nrow(LP), .combine = rbind) %dopar% {
# 
#   id =  rownames(LP)[i]
# 
#   ## get years
#   YRS = LP[id,paste0('X',1992:2020),drop=F]
#   YRS = YRS[,YRS!='NULL',drop=F]
# 
#   ## create output container
#   OUT = data.frame()
# 
#   ## if at least 2 yrs
#   if (length(YRS)>=2) {
# 
#     # get pops
#     OUT[id,'y1'] = colnames(YRS[1])
#     OUT[id,'y2'] = colnames(YRS[length(YRS)])
# 
#     OUT[id,'N1'] = as.numeric(YRS[1])
#     OUT[id,'N2'] = as.numeric(YRS[length(YRS)])
# 
#     # get difference habitat
#     for (d in c(1000,10000,50000)) {
# 
#       h1 = HABITATS[paste0(id,'_d',d,'_',colnames(YRS[1])),,drop=T]
#       h2 = HABITATS[paste0(id,'_d',d,'_',colnames(YRS[length(YRS)])),,drop=T]
# 
#       ### Group in broader classes
#       h1 = as.numeric(unlist(by(unlist(h1), lc_dictionary[names(h1)], sum)))
#       h2 = as.numeric(unlist(by(unlist(h2), lc_dictionary[names(h2)], sum)))
# 
# 
#       ### Use canberra distance to evaluate habitat distance between sites (scales more evenly the when many small classes change vs. one major class change)
#       OUT[id,paste0('d',d)] = as.numeric(dist(rbind(h1,h2), method = 'canberra'))
#     }
# 
#     rownames(OUT) = id
#         return(OUT)
# 
#   }
# }
# 
# # stop multicpu
# stopCluster(cl)
# 
# 
# ## Preapre data for analysis
# tDATA = cbind(LP[rownames(DELTA),], DELTA)
# 
# 
# 
# ## get relative ∆ pop of time
# tDATA$dN = (tDATA$N2-tDATA$N1)/tDATA$N1
# tDATA$dN[tDATA$N1==tDATA$N2]
# tDATA$dN[tDATA$N1==tDATA$N2] = 0
# tDATA$dN[tDATA$dN==Inf] = NA
# 
# # get log change in popsize to have a response ~normal
# tDATA$LdN = log10(tDATA$dN+1.01)
# 
# ## scale distances
# tDATA$dH1 = scale(tDATA$d1000)
# tDATA$dH10 = scale(tDATA$d10000)
# tDATA$dH50 = scale(tDATA$d50000)
# 
# ## add years
# tDATA$mY = scale((as.numeric(substr(tDATA$y1, 2,5)) + as.numeric(substr(tDATA$y2, 2,5)) )/2)
# tDATA$dY = scale(as.numeric(substr(tDATA$y2, 2,5)) - as.numeric(substr(tDATA$y1, 2,5)))
# 
# # Simplify citations
# tDATA$Study = paste0('study_',as.numeric(as.factor(tDATA$Citation)))
# 
# # Correct species nomenclature
# tDATA$Species = paste0(tDATA$Genus,' ',tDATA$Species)
# 
# # Remove missing obs
# tDATA = tDATA[is.na(tDATA$LdN)==F,]
# save(tDATA, file='DATA/1_Proof_of_concept/tDATA.rda')
load('DATA/1_Proof_of_concept/tDATA.rda')




#build model
library(glmmTMB)
library(ggeffects)


### Build null model
MODS = list(    'study' = 'LdN ~ (1 | Study)', # control for study
                'study+region' = 'LdN ~ (1 | Study) + (1 | Region)', # control for study
                'study+region+family+species' = 'LdN ~  (1 | Study) + (1 | Region) + (1 | Species)', # control for species 
                'study+region+family+species+dY' = 'LdN ~ dY + (1 | Study) + (1 | Region)  + (1 | Species)', # control temporal distance
                'study+region+family+species+year' = 'LdN ~ mY +  (1 | Study) + (1 | Region)  + (1 | Species)', # control for year effect
                'study+region+family+species+habitat1k' = 'LdN ~  dH1 +  (1 | Study) + (1 | Region)  + (1 | Species)', # add habitat effect (1km)
                'study+region+family+species+habitat10k' = 'LdN ~ dH10 +  (1 | Study) + (1 | Region) + (1 | Species)', # add habitat effect (10km)
                'study+region+family+species+habitat50k' = 'LdN ~ dH50 +  (1 | Study) + (1 | Region)  + (1 | Species)', # add habitat effect (10km)
                'study+region+family+species+habitat1k*tx' = 'LdN ~  dH1 +  (1 | Study) + (1 | Region)  + (1 | Species) + (dH1 | Family)', # add habitat effect (1km) x Family 
                'study+region+family+species+habitat10k*tx' = 'LdN ~ dH10 +  (1 | Study) + (1 | Region) + (1 | Species)  + (dH1 | Family)', # add habitat effect (10km) x Family
                'study+region+family+species+habitat50k*tx' = 'LdN ~ dH50 +  (1 | Study) + (1 | Region)  + (1 | Species)  + (dH1 | Family)' # add habitat effect (10km) x Family
                
)


### Test alternative models 
AICs = c()
for (m in names(MODS)) {
  
  print(m)
  aic = summary(glmmTMB( as.formula(MODS[[m]]) ,  data = tDATA))$AIC[1]
  AICs[m] = aic
}


## Compare models
barplot(AICs-AICs[1], las=2)


### Final model
MOD = glmmTMB(as.formula(MODS$`study+region+family+species+habitat1k*tx`), data=tDATA)

### Save for making figures
save(MOD, file='DATA/1_Proof_of_concept/tMOD.rda')
save(AICs, file='DATA/1_Proof_of_concept/tAICs.rda')

# Check effects
summary(MOD)

## Double check that spatial correlation is not an issue: 
res = resid(MOD) # extract residuals
mRES = as.numeric(by(res, paste0(tDATA$Longitude, tDATA$Latitude), mean))  # average residuals by site
mLON = as.numeric(by(tDATA$Longitude, paste0(tDATA$Longitude, tDATA$Latitude), mean)) # get mean longitude per site 
mLAT = as.numeric(by(tDATA$Latitude, paste0(tDATA$Longitude, tDATA$Latitude), mean)) # get mean latituude per site
plot(mLON, mLAT, col=colorRampPalette(c('blue','red','yellow'))(10)[cut(mRES, 10)], pch=16) # visualize spatial distribution of residuals
sites_dist = as.dist(st_distance(st_as_sf(data.frame(mLON,mLAT), coords = c("mLON","mLAT"), crs = 4326))/1000) # calcualte distance between sites in km
Moran.I(mRES, as.matrix(sites_dist), alternative = "greater", scaled = T) # run spatial autocorrelation test on residuals


## Check the effect of habitat change on population difference
SUM = summary(MOD) # extract main effects
RE=ranef(MOD) # extract random effects

# get summed random effect + main effect for every species
REsp = (RE$cond$Family$dH1)+SUM$coefficients$cond['dH1','Estimate']
names(REsp) = rownames(RE$cond$Family)

# Create a container for species to class:order dictionary
sp_to_class = unique(paste0(tDATA$Class,':',tDATA$Family))
cl = unlist(lapply(strsplit(sp_to_class, ':'), function(x) {return(x[1])}))
sp = unlist(lapply(strsplit(sp_to_class, ':'), function(x) {return(x[2])}))
names(cl) = sp

# create a dataframe with effects by class and order
RE_taxa = data.frame(REsp, 'cl'=cl[names(REsp)])

# visualize effect of habitat change by taxa
par(mar=c(10,3,1,1))
boxplot(RE_taxa$REsp~RE_taxa$cl, outline=F, las=2)
abline(h=0)




### Check for one species with very positive effect
RE$cond$Family[order(RE$cond$Family$dH1),]


data = tDATA[tDATA$Family=='Motacillidae',]
data

# evident positive effect!
plot(data$LdN~cut(data$d1000, 5))
plot(data$d1000, data$LdN)


