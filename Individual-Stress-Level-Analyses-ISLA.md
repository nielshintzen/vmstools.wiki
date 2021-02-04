# Pa1 Individual Stress Level Analyses ISLA
## Introduction

The economic importance of specific fishing grounds to fishers varies within a fleet. To capture this variation and understand how dependent fishers are to an area we use the individual stress level analysis. We calculate the proportion of income coming from a specific area at the individual level and show the distribution of the individual stress level for the fleet considered. The stress level can be given for different groups (home harbours, vessel size, main gear), helping decision maker understand the sensitivity of closing particular areas and identify the part of the fishery impacted by their decision.

## Closing an area
Let's assume that a large area of the North Sea will be closed to fishing because of alternative usage such as nature conservation (e.g. Natura 2000 areas), energy production (windmill parks or gaz/oil extraction), maritime transport, military activity, etc. 

```
library(vmstools)
library(mapdata)
# let's define an area of interest smack in our data
data(tacsat)
meanLat <- median(tacsat$SI_LATI)
meanLon <- median(tacsat$SI_LONG)
# make a polygon from it
closure <- lonLat2SpatialPolygons(lst=list(data.frame(SI_LONG=meanLon+c(-0.5,-0.5,0.5,0.5,-0.5),
                                       SI_LATI=meanLat+c(-0.25,0.25,0.25,-0.25,-0.25))))

# Plot the area  
X11()
map("worldHires",res=0,fill=T,col="darkgreen",xlim=c(-4,10),ylim=c(48,62)); map.axes()
plot(closure,col="red",add=T)
```
To anticipate the effect this could have on fisheries, policy makers need to understand how important the area was for the fishery. First we can qualitatively assess whether the area is important for the fishery.

```
#Start fresh remake tacsatEflalo (or use your previously saved one)
data(eflalo)
tacsat$LE_RECT <- ICESrectangle(tacsat)
tacsatp <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]
tacsatp$IDX       <- 1:nrow(tacsatp)


tacsatFilter      <- filterTacsat(tacsatp,st=c(1,6),hd=NULL,remDup=T) # quick and dirty way to define actity
tacsatp$SI_STATE  <- 0
tacsatp$SI_STATE[tacsatFilter$IDX] <- 1
tacsatp		  <- subset(tacsatp,SI_STATE == 1)

tacsatEflalo      <- splitAmongPings(tacsat=tacsatp,eflalo=eflalo,
variable="all",level="day",conserve=T)

# calculate the total value per ping and plot it
tacsatEflalo$LE_TOT_VAL <- rowSums(tacsatEflalo[grep("LE_EURO_",names(tacsatEflalo))],na.rm=T)

X11()
plotTools(tacsatEflalo,level="gridcell",xlim=c(-5,10),ylim=c(48,62),zlim=NULL,log=F,gridcell=c(0.1,0.1),color=NULL,control.tacsat=list(clm="LE_TOT_VAL"))
plot(closure,border="red",add=T)
```
## Quantifying historical importance to fisheries
We can see this fishing activity in the area and its closure will directly impact the fishers historically active on those grounds. During the negotiation process the value of the area for the fishing fleet will be a key point. So next we'll quantify this and answer the question how important is the area chosen for our fishery?

```
# identify the pings that fall in the area
# first you want to make sure that you are using the right projection for your data and your shapefile
pings  <- SpatialPoints(tacsatEflalo[c('SI_LONG','SI_LATI')],proj4string=CRS("+proj=longlat +datum=WGS84"))
proj4string(closure) <- CRS("+proj=longlat +datum=WGS84") 

# then see which points are in our closure
closePings <- over(pings,closure)

table(closePings,useNA="ifany")
```
So we have 943 fishing pings falling in the area, or about 3% of the total number of fishing pings!
So how much does this represent in revenue ?

```
# calculate the revenue in the area
tacsatEflalo$closed <- as.factor(!is.na(closePings))

table(tacsatEflalo$closed)

aggregate(tacsatEflalo["LE_TOT_VAL"],by=list(closed=tacsatEflalo$closed),FUN=sum,na.rm=T)

# plot the revenue
library(ggplot2)
r <- ggplot(tacsatEflalo,aes(x=SI_YEAR,weight=LE_TOT_VAL))
r+geom_bar(aes(fill=closed)) + ylab("EURO")
```

### Exercise 1 ###
  1. Calculate the proportion of revenue of the fleet in the proposed closed area 
  2. Is the area more fished during some months?
  3. Let's assume that you are interested in the total landings in KG, not revenue, can you tell how much is fished in the area?

## Identifying the fishery impacted by closure
Now we have a global vision of the historical use of the proposed area closure by the entire fishery. This gives us an average overview that is a useful starting point. Next we want to understand who is impacted. 

```
# first let's look at the number of vessels impacted
aggregate(tacsatEflalo["VE_REF"],by=list(closed=tacsatEflalo$closed),FUN= function(x) length(unique(x)))
 closed VE_REF
1  FALSE    281
2   TRUE     70

```

So we see that 70 vessels have fished in the proposed closure in our historical data. What do the 281 vessels mean?
Then let's look at the gears impacted.

```
aggregate(tacsatEflalo["LE_GEAR"],by=list(closed=tacsatEflalo$closed),FUN= function(x) length(unique(x)))
  closed LE_GEAR
1  FALSE       7
2   TRUE       4
# 4 gears are impacted, let's look a bit closer
# gear plot
r <- ggplot(tacsatEflalo,aes(x=LE_GEAR,weight=LE_TOT_VAL,fill=closed))
r+geom_bar() + ylab("EURO")

```

It is hard to see anything as one gear (OTM) pulls the figure up, so let's try to have a look at the proportional impact on each gear.

```
r <- ggplot(tacsatEflalo,aes(x=LE_GEAR,weight=LE_TOT_VAL,fill=closed))
r+geom_bar(position="fill") + ylab("proportion")

```
If we assume that the proportion of activity of gear in the proposed closed area can be used as a proxy for possibility to reallocate effort to other areas, the higher the proportion of activity in the proposed closure, the more difficult it will likely be to reallocate fishing to other areas. So which gear is the most impacted ?

```
gearclosed <- tapply(tacsatEflalo$LE_TOT_VAL,list(tacsatEflalo$LE_GEAR,tacsatEflalo$closed),FUN=sum,na.rm=T)
gearclosed

# calculate the percentage of revenue impacted
gearclosed[,"TRUE"]/rowSums(gearclosed)*100

```

Lastly we'll look at the species caught in the proposed closure.

```
# select all the species kg 
kgnames <- grep("KG", names(tacsatEflalo),value=T)

# aggregate per year, in and out of the area
kgdat <- aggregate(tacsatEflalo[kgnames],by=list(SI_YEAR=tacsatEflalo$SI_YEAR,closed=tacsatEflalo$closed),FUN=sum,na.rm=T)

# Reshape to access species easily
sppdat <- reshape(kgdat,idvar=c("SI_YEAR","closed"),timevar="species",times=sapply(strsplit(kgnames,"_"),function(x) x[3]),v.names="KG",varying=kgnames,direction="long")

# plot the species
r <- ggplot(sppdat ,aes(x=species,weight=KG,fill=closed))
r+geom_bar() + ylab("proportion")

```
Now we see some species are more impacted than others. You can look at it a bit deeper in the following exercises.  

### Exercise 2 ###
  1. What is the proportion of vessels impacted by the closure (i.e. who fished at least once in the two years of data)?
  2. Are there vessel lengths that are more or less impacted than others? 
  3. What is the top 10 species caught in the area in volume (kg)?
  4. For which species will fishers likely have the most trouble to reallocate their effort to fish them?
  
  
Here we just look at the species in general, if you are using your own data you can also use your knowledge of the fishery to look at whether the species is a target or a bycatch species.

## Calculate individual stress 
We are starting to have a good understanding of the vessel types, gears and species who will be impacted. So we understand the technical characteristics of the fishery impacted by this closure. This step is about understanding the economic and social aspects of the affected fishers. How the impact will be distributed in the fishery, will there be some disproportionate losers that will need extra attention during the negotiations?

We first will calculate a stress level for each vessel for each year. This stress level represents the proportion of historical activity that took place in the proposed closure.

```
# for each point we calculate the proportion of the vessel revenue
tacsatEflalo <- within(tacsatEflalo,{valPerc <- LE_TOT_VAL/ave(LE_TOT_VAL,VE_REF,SI_YEAR,FUN=sum)*100})

# We can then aggregate the value and only keep the part from the closed areas
IndAnalysis <- aggregate(tacsatEflalo["valPerc"],by=list(closed=tacsatEflalo$closed,SI_YEAR=tacsatEflalo$SI_YEAR,VE_REF=tacsatEflalo$VE_REF),FUN=sum,na.rm=T)

IndAnalysis <- subset(IndAnalysis,closed=="TRUE")


plotISLA <- function(data,Var,breaks=c(-.1,0,10,20,30,40,50,75,100)){
      labs <- c("0",paste(">",breaks[2:(length(breaks)-2)],"-",breaks[3:(length(breaks)-1)],sep=""),paste(">",breaks[length(breaks)-1],sep=""))
      
      data$stressVar <- cut(data[,Var],breaks=breaks,labels=labs)
      data$SI_YEAR <- as.factor(data$SI_YEAR)
      m <- ggplot(data, aes(x=stressVar,fill=SI_YEAR),width=0.2)
      print(m + geom_bar(colour='black',position=position_dodge(width=0.9))+theme_bw()+ xlab('% affected by closure')+ylab('number of vessels')+theme(legend.position='bottom',axis.text.x = element_text(angle = 45,vjust=.5)) )
}

plotISLA(IndAnalysis,"valPerc")

``` 
Looking at the data individually you can see that some vessels will be highly affected if the area is closed. As a rule of thumb 10% of the revenue is a large impact on a fisherman. Let's look at how many fishermen are strongly impacted.

```
highImpact <- subset(IndAnalysis,valPerc>=10)
table(highImpact$SI_YEAR)
# 33 vessels had at least 10% of their revenue in the area in 1800 and 20 in 1801

summarizeTacsat(tacsatEflalo)
# 282 vessels in merged tacsatEflalo
```

### Exercise 3 ###
  1. How many vessels fish more than 50% of their revenue in the area in 1800?
  2. What gear do they use? 
  3. Which harbour do they land in?
  
If you have your own data you can also look at the home harbour of the vessel impacted or any other characteristic relevant for your fishery (region, fishery type, etc).  
