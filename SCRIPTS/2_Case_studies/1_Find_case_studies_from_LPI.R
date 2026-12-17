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


## Keep only LP with population size estimates 
lp = LP[LP$Units%in%c('Number of individuals','Individuals','individuals',
                      'Population estimate (individuals)','Estimated number of individuals',
                      'number of individuals','Total number of individuals'),]


## group studies using the same method on the same species
studyXspecies = paste0(lp$Binomial,lp$Citation,lp$Units)

## for every study, check what was the range of the population sizes, and also the number of populations
N = do.call(rbind, by(lp[,paste0('X',1970:2000)], studyXspecies, function(x) { 
  
  rN = range(as.numeric(as.matrix(x)), na.rm=T)
  Npop = nrow(x)
  
  data.frame('min'=rN[1],'max'=rN[2], Npop)
  
  }))

## retain only studies with at least 3 pops
N = N[N$Npop>=3,]

### Interesting case studies can be picked from this shortlist: 
N[order(N$max, decreasing=T),]




