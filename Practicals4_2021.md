# Uncertainty in spatial fisheries data
##  work in progress
## Introduction
VMS and logbook data are linked a posteriori to increase the spatial resolution of fishing activities. In this part we investigate how the assumptions made while linking the data influence the results of spatial analysis. We will look at three main aspects of uncertainty in this tutorial: 

  1) definition of vessel activity (i.e. when a vessel is fishing) based on speed thresholds
  2) distribution the daily catch per ICES rectangle (resolution in logbooks) on fishing VMS points
  3) temporal resolution of VMS data (interval between to pings) and how it relates to the spatial resolution of maps as more frequent pings allow higher resolution maps.

## Definition of vessel activity based on Fishing speed threshold
In VMS data we have a number of iportant information but the status of the fishing vessel (fishing or not) is missing. Because of this we have to estimate the activity based on the information available, speed (as seen in the [practical 3](Practicals3)). Once a VMS point is linked to a fishing trip in the logbook (based on vessel ID and date), we can also include information about the gear operated at the time. With gear and speed it is possible to estimate whether a vessel is fishing but how do the different estimation methods differ?

```
library(vmstools)
data(tacsat)
data(eflalo)

tacsatp <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]

# checking the different gears
table(tacsatp$LE_GEAR)
# DRB   GNS   MIS   OTB   OTM   PTB   TBB 
#  680     9   123 13527 12249    91 54140 

# Looking at TBB separately
TBB <- subset(tacsatp,LE_GEAR == "TBB" & format(SI_DATIM,format='%Y') == 1801 & !is.na(SI_SP))

#Let's see what speed profiles are associated with this gear
library(ggplot2)
X11()
ggplot(TBB,aes(x=SI_SP))+xlim(c(0,20)) + geom_histogram(binwidth=0.3) + xlab("Knots")

```
Based on the speed distribution of beam trawlers we can estimate that between 3 and 8 knots, the vessels are fishing.


```
# create the SI_STATE variable
TBB$SI_STATE <- NA

# correct the state based on your knowledge 
# here we assume that for TBB
# speed < 3 kn --> floating
# 3kn <= speed <= 8 kn --> fishing
# 8kn > speed --> steaming
TBB[TBB$SI_SP<3,]$SI_STATE <- "h"
TBB[TBB$SI_SP>=3&TBB$SI_SP<=8,]$SI_STATE <- "f"
TBB[TBB$SI_SP>8,]$SI_STATE <- "s"

#Lets look at the results
X11()
ggplot(TBB,aes(x=SI_SP, fill=SI_STATE))+xlim(c(0,20)) + geom_histogram(binwidth=0.3) + xlab("Knots")
```
This feels about right, on average, the states are well defined. 
Now lets look at our data a bit closer to check whether the gear was the right level to look at. 
Beam trawls (TBB) are used for different types of fisheries, targeting different fish species. 
Those different fisheries use different mesh sizes that we can also use to investigate the speed distribution by fishery.

```
# let's add mesh sizes
TBB$LE_MSZ <- eflalo$LE_MSZ[match(TBB$FT_REF,eflalo$FT_REF)]

# to make categories, we can look at the distribution of the mesh sizes
ggplot(TBB,aes(x=LE_MSZ))+ geom_histogram()

# here we have 3 groups, less than 25, 80-90 and >100mm
TBB$MSZ_cat <- cut(TBB$LE_MSZ, breaks=c(0,50,100,130))

# now let's look again if the speed thresholds we've used correspond to to different fisheries
ggplot(TBB,aes(x=SI_SP, fill=SI_STATE))+xlim(c(0,20)) + geom_histogram(binwidth=0.3) + xlab("Knots")+facet_wrap(~MSZ_cat,scales="free_y",ncol=1)

```
Note how the middle peak seems to move to higher speed with larger meshsizes (big fish swim faster?).
It seems that we got it right for the middle category but the one with the smallest mesh size seems particularly off.

### Exercise 1 - What impacts fishing speed?
In this first exercise you'll be investigating some systematic sources of uncertainty that you can correct by looking more closely at your data.
  1. Does vessel size have an impact on the speed threshold? How does it work?
  2. Is there a seasonal pattern visible in the speed threshold? What would you expect?
  
Other factors known to impact the speed thresholds are fuel price, direction (empty going to fishing grounds or full coming back), weather conditions, etc. 
If those factors are important, one could develop a function taking those factors into account.

How much of a difference does it make if we improve the speed thresholds?

For this next step we'll define the activity using the activityTacsat() function (already seen in [practical 3](Practicals3)).

```
#Analyse a selection of the data, a window will pop-up!
require(tcltk) #- install.packages("tcltk",repos=getOption("repos"))

# let's include our mesh size
TBB$LE_GEARorig <- TBB$LE_GEAR
TBB$LE_GEAR     <- paste(TBB$LE_GEAR,TBB$MSZ_cat,sep="-")
X11()
storeScheme   <- activityTacsatAnalyse(TBB,units="year",analyse.by="LE_GEAR")

require(mixtools) #- install.packages("mixtools",repos=getOption("repos"))

#After analysing the peaks, its time to let the magic fit normal density distributions to the data
res           <- activityTacsat(TBB,units="year",analyse.by="LE_GEAR",storeScheme)

TBB$SI_STATE2 <- res
```
Now we have two different activity estimates, let's look at whether there are differences and plot them on maps.

```
# Let's plot the two sets of data
require(RColorBrewer)

#Sort the data and calculate the effort
TBB <- sortTacsat(TBB) #Make sure it is ordered correctly

TBB <- effort(TBB, by = "byRow", unit = "hours",fill.na=T)

# calculate fishing effort based on the 2 activity definitions
TBB <- within(TBB,{Fishing1 <- as.numeric(SI_STATE=="f")  # put 1 if the state is fishing
                   Fishing2 <- as.numeric(SI_STATE2=="f")
                   fishEff1 <- Fishing1 * EFFORT 
                   fishEff2 <- Fishing2 * EFFORT 
                   })

plotTools(TBB,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),color=NULL,control.tacsat=list(clm="fishEff1"))
title("fishing effort - fixed speed")
X11()
plotTools(TBB,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),color=NULL,control.tacsat=list(clm="fishEff2"))
title("fishing effort - tacsatActivity gear + meshsize")
```
We see some differences on the maps, luckily those are limited! we can try to identify hotspots of differences by looking at the differences between the two indicators.

```
colSums(TBB[c("fishEff1","fishEff2")],na.rm=T)

# calculate difference
TBB <- within(TBB,{Fishdiff <- fishEff1 - fishEff2
                   })
plotTools(TBB,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="Fishdiff"))
title("fishing effort fixed minus tacsatActivity")

```

With the fixed speed we estimate 42.260hr of fishing while with tacsatActivity including meshsizes, "only" 36.232hr.
That's 15% difference and on the map we can see that the darker points are located along the western coast, indicating that we have most differences between our two indicators there. 

### Exercise 2 - Visualize effect of different speeds 
  1. Check the thresholds define automatically for each meshsize category. How do they differ from the fixed one? 
  2. In Exercise 1 you investigated how other factors may impact speed of fishing. Check how those factors impact the effort maps and total effort 
  3. Try this analysis for another gear, e.g. OTB


Effort is an important indicator, especially in input based management. Other indicators that can be important for management are landings and value of landings.

```
# calculate  total landings and value and fishing effort

  TBB <- within(TBB, {LE_GEAR <- LE_GEARorig
                    SI_STATE <- ifelse(SI_STATE=="f",1,0)
                    })
  # first allocate the landings based on the activity based on fixed speed thresholds
  TBBfxsp_catch      <- splitAmongPings(tacsat=TBB,
                            eflalo=subset(eflalo,LE_GEAR == "TBB" & substring(LE_CDAT,7) == "1801"),
                            variable="all",level="day",conserve=T)

  # then do the same with the activity based on mesh size caluclated with tacsatActivity  
  TBB2 <- within(TBB,{SI_STATE <- ifelse(SI_STATE2=="f",1,0)})

  TBBmsz_catch      <- splitAmongPings(tacsat=TBB2,
                                  eflalo=subset(eflalo,LE_GEAR == "TBB" & substring(LE_CDAT,7) == "1801"),
                                  variable="all",level="day",conserve=T)

  TBBcatch <- rbind(cbind(TBBfxsp_catch,method="fixedSpeed_gear"),
                    cbind(TBBmsz_catch, method="activityTacsat_msz"))

  # Calculate total landings
  TBBcatch$LE_KG_TOT  <- rowSums(TBBcatch[c(grep("KG",colnames(TBBcatch)))],na.rm=T)
  TBBcatch$LE_EURO_TOT  <- rowSums(TBBcatch[c(grep("EURO",colnames(TBBcatch)))],na.rm=T)

  # Calculate fishing effort
  TBBcatch <- within(TBBcatch,FishEff <- EFFORT * SI_STATE)

aggregate(TBBcatch[c("LE_KG_TOT","LE_EURO_TOT","FishEff")],by=list(TBBcatch$method),FUN=sum,na.rm=T)
```
We see again the difference in total fishing effort.
The total landings in kg and euro are the same (which makes sense as they are allocated proportionally).
Let's check whether there are difference when we select a specific area.
Let's select an area along the coast and estimate the differences in indicators there.

```
# draw area
coastal <- lonLat2SpatialPolygons(lst=list(data.frame(SI_LONG=3.6+c(-0.5,0.2,0.4,-0.3,-0.5),
                                       SI_LATI=51.7+c(-0.25,0.25,0.25,-0.25,-0.25))))
plotTools(TBB,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="Fishdiff"))
title("fishing effort fixed minus tacsatActivity")
plot(coastal,border="black",add=T)

# calculate the indicators in that area
pings  <- SpatialPoints(TBBcatch[c('SI_LONG','SI_LATI')],proj4string=CRS("+proj=longlat +datum=WGS84"))
proj4string(coastal) <- CRS("+proj=longlat +datum=WGS84") 

# then see which points are in our closure
coastPings <- over(pings,coastal)

TBBcatch$coastal <- as.factor(!is.na(coastPings))
aggregate(TBBcatch[c("LE_KG_TOT","LE_EURO_TOT","FishEff")],by=list(method=TBBcatch$method,coastal=TBBcatch$coastal),FUN=sum,na.rm=T)
 
```
So we see about 30% less effort when taking the meshsize into account, 1% less value and 1% more landings. How can this be explained?


An area where there are special restrictions is the 12 mile zone. 
Larger vessels (>225kw) are not allowed to fish within 12 nm of the coast.

Save the [twelve miles zone polygon](files/twelveMile.RData "Twelvemile RData") on your computer.
```
load("./output/twelveMile.RData")
X11()
plotTools(TBB,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="Fishdiff"))
title("fishing effort fixed minus tacsatActivity")
plot(twelveMile, add=T)

```
Given the proximity with the coast and the density of potential observers, it is unlikely that fishers would illegally fish in those areas. 
However they will probably reduce speed while arriving close to harbour, leading to "steaming" pings being classified as "fishing" pings. 

### Exercise 3 - implications for management
1. Map the fishing effort in the twelve nm zone for the vessels not supposed to fish there (>225kW, use the variable "VE_KW" from eflalo), with the 2 activity estimations.
2. Quantify the value of landings and landings in the twelve nm zone for those vessels.
2. How can you manually correct this error of classification?

## The case of passive gear fisheries

Using speed to define activity is particularly valid for active gears (with the uncertainties pointed above).
In case of passive gears, we are interested in the soaking time. This can be inferred from the logbooks, more research and methods still need to be developed for those fisheries. 

```
data(eflalo)
GNS <- subset(eflalo,LE_GEAR == "GNS")
GNS$FT_LDATIM <- as.POSIXct(paste(GNS$FT_LDAT,GNS$FT_LTIME),format="%d/%m/%Y %H:%M:%S")
GNS$FT_DDATIM <- as.POSIXct(paste(GNS$FT_DDAT,GNS$FT_DTIME),format="%d/%m/%Y %H:%M:%S")
GNS$outHarb <- GNS$FT_LDATIM - GNS$FT_DDATIM
barplot(table(GNS$outHarb)) #peak between 2 - 11h
GNSsub <- subset(GNS,outHarb >=2 & outHarb <=11)
barplot(table(hour(GNSsub$FT_DDATIM))) #nice peak between 5-9 AM
barplot(table(hour(GNSsub$FT_LDATIM))) #a bit more mixed
```
 
## Catch distribution 

As seen earlier in this and other practicals, catch is distributed using the splitAmongPings function. This function comes with the assumption that the kilo and euro of fish are distributed evenly among the pings that correspond to the eflalo level chosen.

Here we will play with the splitAmongPings function and the resolution of eflalo level you chose to assign the landings and revenue (trip, day, ICES rect). 
Up to now we've allocated landings and value based on the highest resolution available (day).
Let's check how changing this parameter affects the result of our indicators.

```
# always good to have a look at the documentation
?splitAmongPings

# let's prepare the data for splitAmongPings ==> chose another gear for a change
OTB <- subset(tacsatp,LE_GEAR == "OTB" & format(SI_DATIM,format='%Y') == 1801 & !is.na(SI_SP))

# define activity based on activityTacsat
storeScheme   <- activityTacsatAnalyse(OTB,units="year",analyse.by="LE_GEAR")

res           <- activityTacsat(OTB,units="year",analyse.by="LE_GEAR",storeScheme)

OTB$SI_STATE <- res
  

head(OTB)

# distribute catch per day
 OTB_day      <- splitAmongPings(tacsat=OTB,
                                  eflalo=subset(eflalo,LE_GEAR == "OTB" & substring(LE_CDAT,7) == "1801"),
                                  variable="all",level="day")
  # Only keep total landings
OTB_day$LE_KG_TOT  <- rowSums(OTB_day[c(grep("KG",colnames(OTB_day)))],na.rm=T)
OTB_day$LE_EURO_TOT  <- rowSums(OTB_day[c(grep("EURO",colnames(OTB_day)))],na.rm=T)
OTB_day <- OTB_day[c(names(OTB),"LE_KG_TOT","LE_EURO_TOT")]

X11()
plotTools(OTB_day,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_KG_TOT"))
title("OTB - TOT KG - level='day'")
points(OTB_day$SI_LONG,OTB_day$SI_LATI,add=T,pch=".",cex=2)

X11()
plotTools(OTB_day,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_EURO_TOT"))
title("OTB - TOT EURO - level='day'")
points(OTB_day$SI_LONG,OTB_day$SI_LATI,add=T,pch=".",cex=2)

# distribute catch per ICESrectangle
 OTB_rect      <- splitAmongPings(tacsat=OTB,
                                  eflalo=subset(eflalo,LE_GEAR == "OTB" & substring(LE_CDAT,7) == "1801"),
                                  variable="all",level="ICESrectangle")
  # Only keep total landings
OTB_rect$LE_KG_TOT  <- rowSums(OTB_rect[c(grep("KG",colnames(OTB_rect)))],na.rm=T)
OTB_rect$LE_EURO_TOT  <- rowSums(OTB_rect[c(grep("EURO",colnames(OTB_rect)))],na.rm=T)
OTB_rect <- OTB_rect[c(names(OTB),"LE_KG_TOT","LE_EURO_TOT")]

X11()
plotTools(OTB_rect,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_KG_TOT"))
title("OTB - TOT KG - level='ICESrectangle'")
points(OTB_rect$SI_LONG,OTB_rect$SI_LATI,add=T,pch=".",cex=2)


X11()
plotTools(OTB_rect,level="gridcell",xlim=c(0,8),ylim=c(50,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_EURO_TOT"))
points(OTB_rect$SI_LONG,OTB_rect$SI_LATI,add=T,pch=".",cex=2)
title("OTB - TOT EURO - level='ICESrectangle'")

```
We can see some differences on the maps for the full fishery.
Now let's try to look at a single trip.

```
# let's select a trip with many points
table(OTB$FT_REF)

X11()
plotTools(subset(OTB_rect,FT_REF==296880),level="gridcell",xlim=c(3,7),ylim=c(53,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_KG_TOT"))
title("FT_REF==296880 - TOT KG - level='ICESrectangle'")
points(subset(OTB_rect,FT_REF==296880)$SI_LONG,subset(OTB_rect,FT_REF==296880)$SI_LATI,add=T,pch=".",cex=2)
sum(subset(OTB_rect,FT_REF==296880)$LE_KG_TOT)

X11()
plotTools(subset(OTB_day,FT_REF==296880),level="gridcell",xlim=c(3,7),ylim=c(53,56),zlim=NULL,log=F,gridcell=c(0.1,0.05),control.tacsat=list(clm="LE_KG_TOT"))
title("FT_REF==296880 - TOT KG - level='day'")
points(subset(OTB_day,FT_REF==296880)$SI_LONG,subset(OTB_day,FT_REF==296880)$SI_LATI,add=T,pch=".",cex=2)

sum(subset(OTB_day,FT_REF==296880)$LE_KG_TOT)

```
There can be substantial difference seen at the level of a trip. 
You can also try to run it with the lowest resolution (trip level) which would be the level you would have if you only had access to pay slips from the auctions and not the full logbook.
So if you trust your data you should use the highest level possible. 
Changing it can also give you an estimate of the uncertainty around your estimate in case you doubt the data provided in the logbooks is correct.

One thing very visible at the trip level are the gaps between pings (black dots) and the fact that catch is only allocated to pixels with an observation.
It is possible to also play with the resolution of tacsat pings and increase the number of pings using interpolation ([Practical 5](Practicals5))
```

```

### Exercise 4
  1. increase the resolution of the pings to every 15mins. What happens to the size of your data?
  2. look at the effect of changing the resolution for a single trip
  
## Temporal resolution of pings

In vmstools we actually have access to such a high frequency dataset

frequency of pings
make map of effort
subset to every 2 hours
make map of effort
zoom in on 1 trip

using VMShf look at the difference 

### Exercise 5
  1. from the 2hr resolution vmshf interpolate the data to the original resolution
  2. compare the resulting effort
