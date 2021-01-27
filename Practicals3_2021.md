# Practical a3: Bycatch & high risk areas #

## Introduction ##

The risk to repeatably catch small sized fish or vulnerable species has strong
spatial correlation. We demonstrate how to display spatial species distribution-at-length
from survey data and calculate spatial overlap with the fisheries from VMS and logbook data.
We calculate a measure of spatial correlation of unwanted bycatch to come up with a
measure that indicates the distance between consecutive fishing tows
with low probability of similar catch composition.

## Workflow ##
  1. We will get hold of IBTS and BTS data on starry ray (vulnerable species).
  2. We will make an estimate of numbers based on a grid based approach
  3. We overlay the grids with that of VMS data to study the overlap and take some
     relatively simple statistics to describe the correlation in space for the starry ray
     and the fishing data.
  4. We will setup some simple statistical analyses tools to study the distance
     between hotspots of starry ray (and prepare some depth data to be used as a co-variate later on)
  5. We will setup a model with both the VMS and the IBTS data to study the spatial
     overlap in more statistical terms
  

## 1a. The IBTS data ##

We will use International Bottom Trawl Survey (IBTS) data and Beam Trawl Survey (BTS) data.
In this case we download the data for starry ray. Things don't look so bright for this species
considering the latest [advice](http://ices.dk/sites/pub/Publication%20Reports/Advice/2019/2019/rjr.27.23a4.pdf).
The dataset on the IBTS contains the CPUE per length per haul and can be dowloaded from datras.ices.dk.

Please be mindful of the chuncks of code we need for this. It is recommended to go through the
IBTS and BTS data processing reasonably quickly so you have more time to study the
application.

```
library(vmstools)
library(rgdal)
library(mgcv)
IBTS <- read.csv("CPUE per length per haul per hour_2021-01-24 15_16_38.csv", stringsAsFactors = F)
```

The lengths have units mm and the CPUE has units number per hour. "Zero hauls" are included (hauls where no individuals are counted)

```
IBTS$NoPerHaul <- round(IBTS$CPUE_number_per_hour*(IBTS$HaulDur/60))
IBTS <- within(IBTS, haulCode <- paste0(Year, Survey, Quarter, Ship, HaulNo, ShootLat, ShootLong))
```

To get swept area information for the IBTS we need to read in the HH records of the IBTS.
These HH records are available in the IBTS exchange files. The swept areas can be
calculated from the travelled distance and the door spread or wing spread.
Missing values for these variables are coded as -9. In the R code those converted into NAs.
We make a haul identifier for the hauls like we did for the count data.

```
IBTSHH <- read.csv("Exchange Data_2021-01-24 15_21_28.csv", stringsAsFactors = F)
IBTSHH <- within(IBTSHH, haulCode <- paste0(Year, Survey, Quarter, Ship, HaulNo, ShootLat, ShootLong))

IBTSHH[which(IBTSHH$DoorSpread == -9),"DoorSpread"]   <- NA
IBTSHH[which(IBTSHH$Distance == -9),"Distance"]       <- NA
IBTSHH[which(IBTSHH$WingSpread == -9),"WingSpread"]   <- NA
```

We have to calculate the surface area trawled during an IBTS haul.

```
#- A surface is calculated by multiplying wing spread by distance. Both are in metres.
#  The resulting surface is thus in m2. This is converted to km2 by dividing by 1e+06.
IBTSHH$surface    <- (an(IBTSHH$Distance) * an(IBTSHH$WingSpread))/1e+06
```

Next, only relevant variables are selected.
```
IBTSHH            <- IBTSHH[names(IBTSHH) %in% c("haulCode", "surface", "HaulDur",
                                                 "Doorspread","Distance","WingSpread")]
```

As you can see from the data, surface area trawled is often missing. So let's see if
we can fill those numbers in. Ploting the surface against haul duration and using
a simple linear model (without intercept) we hope to find a relationship.
```{r, eval=TRUE, echo=TRUE, dpi=600}
plot(x=IBTSHH$HaulDur,y=IBTSHH$surface, pch=20, main= "IBTS", xlab= "Haul duration ( minutes)", ylab="Surface (km2)", xlim=c(0,80))
linmod <- lm(surface~ -1 + an(HaulDur), data=IBTSHH)
summary(linmod)
abline(linmod, lty=2)
```

Indeed, there is a good relationship, where each minute of haul duration adds 0.00227 km2
haul surface for the IBTS. This relationship is used to calculate the surface of
hauls where only haul duration is known.
```
IBTSHH[is.na(IBTSHH$surface),"surface"] <- an(predict(linmod,newdata=IBTSHH))[is.na(IBTSHH$surface)]
```

Merge the haul information to the full cpue set, but let's not overwrite haulDur
```
IBTSHH      <- IBTSHH[,-grep("HaulDur",colnames(IBTSHH))]
IBTS        <- merge(IBTS, IBTSHH,by= "haulCode", all.x=T, all.y=F)
```

Let's have a look at how many datapoints we have in each year and perhaps subset the dataset if necessary

```
plot(table(IBTS$Year))
#- Seems like 1999 is a good starting year
IBTS        <- subset(IBTS,Year >= 1999)
```

## 1b. The BTS data

We have a similar but slightly different data set for BTS. Here, the "zero hauls" have
lengthclass NA and the number per haul is NA. These observations are then set to
zero, so that we have the same structure as in the IBTS data set.

```
BTS         <- read.csv("CPUE per length per Hour and Swept Area_2021-01-26 09_37_44.csv", stringsAsFactors = F)
BTS[which(is.na(BTS$LngtClass)),"NoPerHaul"]  <- 0
BTS[which(is.na(BTS$LngtClass)),"LngtClass"]  <- 0

#- Subset similar to the IBTS data
plot(table(BTS$Year))

BTS         <- subset(BTS,Year >= 1999)
```

The BTS swept area estimate is rounded, and thus not very useful. That's why we will
recalculate it: the distance and beam width are in m, so the surface is in m2, and divided by 1e+06 to get km2
```
#- Calculate Swept area
BTS$surface <- (BTS$DistanceDerived * BTS$BeamWidth)/1e+06
summary(BTS$surface)
summary(BTS$HaulDur)
```

Next, we make a unique haul code for the BTS, as we did for IBTS
```
#- Make haul code
BTS <- within(BTS, haulCode <- paste0(Year, Survey, Quarter, Ship, HaulNo, ShootLat, ShootLong))
```

The BTS and IBTS datasets need to be combined into one, using rbind() to combine
them by rows. The datasets can only be combined if they have the same columns.
The columns that are shared by the two data sets are found using intersect().
```
cols        <- intersect(colnames(BTS), colnames(IBTS))
cpue        <- rbind(BTS[,cols],IBTS[,cols])
#- Remove CPUE per hour that we do not need now that we have counts
cpue        <- cpue[,!names(cpue)=="CPUE_number_per_hour"]
```

Now that the IBTS and BTS data sets are combined we want to make a set where we
have counts for all hauls and all lenghts. This means first making an dentifier
for each unique haul (based on the information we have for all the hauls). This
identifier is used to make a "trawllist" where all the information for the hauls
is stored together with its unique identifier.

Once the trawllist is made, we use expand.grid() to make a combination of all hauls
and lenght classes. This set is merged with our original data set.


Now that the IBTS and BTS data sets are combined we want to make a set where we
have counts for all hauls and all lenghts. This means first making an dentifier
for each unique haul (based on the information we have for all the hauls).
This identifier is used to make a "trawllist" where all the information for the
hauls is stored together with its unique identifier.

Once the trawllist is made, we use expand.grid() to make a combination of all hauls
and lenght classes. This set is merged with our original data set.

```
trawllist   <- cpue[!duplicated(cpue$haulCode),!names(cpue) %in% c("Species","AphiaID","NoPerHaul","Sex", "LngtClass")]

#- Expand grid
hxl         <- expand.grid(haulCode=unique(cpue$haulCode),LngtClass=unique(cpue$LngtClass), stringsAsFactors = F)
full_cpue   <- merge(hxl,cpue[names(cpue) %in% c("haulCode", "LngtClass","NoPerHaul")], all.x=T)
rm(hxl)
```

After we merged all possible combinations with the data we now have NAs for those
lengts and hauls where the catch is zero, and so we set those to zero. This data
is subsequently merged to the trawllist so that we have all information together.

```
full_cpue[is.na(full_cpue$NoPerHaul),]$NoPerHaul <- 0
full_cpue   <- merge(full_cpue,trawllist, all.x=T)
```

The records that have lenghts equal to zero (that indicated zero hauls in our original set)
now need to be removed because we have all the information we need (these hauls now
have zero catch for the full length range observed in the survey).

```
#now remove zero lengths
full_cpue   <- full_cpue[full_cpue$LngtClass > 0,]
```

For our spatial correlation we will need an isomorphic coordinate system. Therefore
we transform the latitudes and longitudes to UTM coordinates. For this transformation,
UTM zone 31U is used. For more information on the UTM coordinate [see](http://en.wikipedia.org/wiki/Universal_Transverse_Mercator_coordinate_system).
The UTM coordinates are given in meters, and a division by 1000 makes grid units into kilometers.

```
UTM           <- project(cbind(full_cpue$ShootLong, full_cpue$ShootLat), "+proj=utm +zone=31U ellps=WGS84")
full_cpue$Xkm <- UTM[,1]/1000
full_cpue$Ykm <- UTM[,2]/1000
```

The code we will use later on does not like special characters in some of the
variable names, like the hyphen in "NS-IBTS". Therefore we rename the survey to NSIBTS.
```
full_cpue <- transform(full_cpue, Survey=gsub("NS-","",Survey))
```

## 2. Number at a grid-based approach ##

Let's have a look at the data and grid it. As we don't have so many observations,
we just plot them all together. For that, we aggregate all numbers caught over the years
and show them spatially. Because of the design of the IBTS survey, a certain larger grid
pattern arises as hauls are scheduled to take place within an ICES rectangle and often
do not appear on the borders of rectangles.

```
xrange        <- range(pretty(range(full_cpue$ShootLong),11))
yrange        <- range(pretty(full_cpue$ShootLat,11))
grd           <- createGrid(xrange,yrange,resx=0.05,resy=0.05,type="SpatialGridDataFrame",exactBorder=T)

spCPUE        <- SpatialPoints(data.frame(SI_LONG=full_cpue$ShootLong,SI_LATI=full_cpue$ShootLat))
full_cpue$grID<- over(spCPUE,as(grd,"SpatialGrid"))

resSurvey     <- aggregate(full_cpue$NoPerHaul,by=list(full_cpue$grID,full_cpue$Survey),FUN=sum,na.rm=T)
colnames(resSurvey) <- c("grID","Survey","N")

grd@data$data <- 0
grd@data$IBTS <- 0
grd@data$BTS  <- 0
grd@data$IBTS[subset(resSurvey,Survey=="IBTS")$grID] <- log(subset(resSurvey,Survey=="IBTS")$N) #log trans-form for illustration purposes
grd@data$BTS[ subset(resSurvey,Survey=="BTS" )$grID] <- log(subset(resSurvey,Survey=="BTS" )$N)
spplot(grd,zcol=c(2,3))
```

Only in 1129 grid cells we end up with registrations. That is not a lot

## 3. Overlay grid with VMS data ##

There are two ways forward here. 1: we load both tacsat and eflalo, merge them and select
those trips where starry ray has been landed and investigate the spatial overlap of the fishing fleet
bycatching starry ray and the distribtion of starry ray or 2: we look at the distribution
of bottom trawl gear as these have the potential to have an interaction with starry ray.
In this case, landings of starry ray are rare and there is not much information in the logbooks,
so we have to go with option 2.

We have to load the tacsat and eflalo data to get gear specifications,
apply a simple speed rule to only consider fishing activity and calculate some
measure of effort.


```
#- Load the data and select only bottom trawl gear
data(tacsat)
data(eflalo)
tacsatp         <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]
subtacsat       <- subset(tacsatp,LE_GEAR %in% c("DRB","OTB","PTB","TBB"))

#- Apply a very simple speed rule to only select fishing pings
subtacsat$SI_STATE <- ""
subtacsat$SI_STATE[which(subtacsat$LE_GEAR == "TBB" & subtacsat$SI_SP >=2 & subtacsat$SI_SP <= 8)] <- "f"
subtacsat$SI_STATE[which(subtacsat$LE_GEAR == "DRB" & subtacsat$SI_SP >=1 & subtacsat$SI_SP <= 6)] <- "f"
subtacsat$SI_STATE[which(subtacsat$LE_GEAR == "OTB" & subtacsat$SI_SP >=1 & subtacsat$SI_SP <= 5)] <- "f"
subtacsat$SI_STATE[which(subtacsat$LE_GEAR == "PTB" & subtacsat$SI_SP >=1 & subtacsat$SI_SP <= 5)] <- "f"
subtacsat           <- subset(subtacsat,SI_STATE == "f")


#- Let's calculate interval time so we can use a measure of effort
subtacsat       <- intervalTacsat(subtacsat,level="trip",fill.na=T)
spTacsat        <- SpatialPoints(data.frame(SI_LONG=subtacsat$SI_LONG,SI_LATI=subtacsat$SI_LATI))
subtacsat$grID  <- over(spTacsat,as(grd,"SpatialGrid"))

#- Project onto the grid
resEffort       <- aggregate(subtacsat$INTV,by=list(subtacsat$grID),FUN=sum,na.rm=T)
colnames(resEffort) <- c("grID","effort")

#- Lets visualize and add the data to the same grid object
grd@data$effort <- 0
grd@data$effort[resEffort$grID] <- log(resEffort$effort)
spplot(grd,zcol=c(2:4))
```

### Calculate the spatial overlap ###

For the time being, we work with the spatial overlap without any time-dimension. The main
reason is that the VMS data is from the year 1800 and 1801 and hence not quite
compatible with the IBTS and BTS data from 1999 onwards.
It should not be too complex however to expand the calculation below and calculate
the spatial overlap for multiple years.

First of all, the units in each of the effort and IBTS,BTS datasets are different.
VMS has fishing hours while IBTS,BTS has numbers caught. There is furthermore a difference
between the catchability of the IBTS and the BTS that we need to consider.
As such, we suggest to work with proportional data.

```
#- First convert back our log-transformed data
grd@data$effort[resEffort$grID] <- resEffort$effort
grd@data$IBTS[subset(resSurvey,Survey=="IBTS")$grID] <- subset(resSurvey,Survey=="IBTS")$N
grd@data$BTS[ subset(resSurvey,Survey=="BTS" )$grID] <- subset(resSurvey,Survey=="BTS" )$N

#- Calculate the proportion of effort / numbers in each grid cell and add to the data.frame
grd@data <- cbind(grd@data,
                  sweep(grd@data[,c("effort","IBTS","BTS")],2,colSums(grd@data[,c("effort","IBTS","BTS")],na.rm=T),"/"))
colnames(grd@data)[5:7] <- paste0("prop",colnames(grd@data)[5:7])
```

For this to become a sensible approach, we must first define our study area. Let's take
the North sea. We project the midpoints of our grid cells onto the spatial representation
of the North Sea and calculate if these midpoints are in or outside the area.

```
data(ICESareas)
spGrd     <- as(grd,"SpatialPoints")
proj4string(spGrd) <-  "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
inNS      <- over(spGrd,as(subset(ICESareas,Major_FA == 27 & SubArea == 4),"SpatialPolygons"))
grd@data$inNS <- ifelse(inNS>0,1,0)
spplot(subset(grd,inNS==1),zcol=1) #- Looks about right!
```

There are many different ways to calculate the spatial overlap.
  1. Look at the unique area they have in common
  2. Have the area weighted by the intensity of fishing and density of the resource
  3. Look up some alternatives in this [paper](https://www2.unil.ch/biomapper/Download/Hurlbert-Eco-1978.pdf)

```
#- Subset the data to only have the North Sea grid cells
overlapData     <- subset(grd@data,grd@data$inNS == 1)
nGridcells      <- nrow(overlapData)

#- Count the number of grid cells for which there is an overlap
nUniqueOverlap  <- length(which(rowSums(overlapData[,c("propIBTS","propBTS")])>0 & overlapData$propeffort >0))
nUniqueOverlap / nGridcells * 100 #Percent overlap in entire study area
```

All in all, this comparison is not very fair. First of all, there are a lot of spatial gaps
in the data, especially in the BTS and IBTS data that affect the calculation quite a bit.
We could limit ourselves to just calculate the overlap in the area where the starry ray has
been found.

```
overlapData     <- subset(grd@data,grd@data$inNS == 1 & rowSums(grd@data[,c("propIBTS","propBTS")])>0)
nGridcells      <- nrow(overlapData)

nUniqueOverlap  <- length(which(rowSums(overlapData[,c("propIBTS","propBTS")])>0 & overlapData$propeffort >0))
nUniqueOverlap / nGridcells * 100 #Percent overlap in the area where we have positive recordings for starry ray in either IBTS or BTS
```

Now let's weigh these by the proportions of density we find in each of these areas

```
overlapData$propSurvey  <- rowSums(overlapData[,c("propIBTS","propBTS")])
overlapData             <- orderBy(~propSurvey,data=overlapData)
plot( x=(cumsum(overlapData$propSurvey)*100/2),
      y=(cumsum(overlapData$propeffort)*100),type="l",
      xlab="Percentage survey density",ylab="Percentage fishing effort")
```

### Exercise 1 ###
  1. What is the proportion of fishing effort associated with 50% of the starry ray density?

## 4. Correlation of starry ray and fishing ping data

Another interesting aspect is to investigate how close hotspots occur in space.
Realistically, we should do this of course being mindful of time as well. But given
the sparce data that we have, and since this is a practical and not a scientific paper
we'll keep things a little simpler

We define a hotspot as the top 10% of the gridcells with the highest densities.
We then look at the distance between these hotspots and infer some rule-of-thumb
to guide fishers how far they would need to steam to avoid catching another hotspot.

```
#- Identify the hotspots
overlapData     <- subset(grd@data,grd@data$inNS == 1 & rowSums(grd@data[,c("propIBTS","propBTS")])>0)
overlapData$propSurvey  <- rowSums(overlapData[,c("propIBTS","propBTS")])
q90             <- quantile(overlapData$propSurvey,prob=0.9,na.rm=T)
hotSpots        <- overlapData[which(overlapData$propSurvey>q90),]

#- Add the coordinates of the gridcells of these hotspots
hotSpots        <- cbind(hotSpots,coordinates(grd)[an(rownames(hotSpots)),])
distances       <- matrix(NA,nrow=nrow(hotSpots),ncol=nrow(hotSpots))
for(i in 1:nrow(hotSpots)){
  for(j in 1:nrow(hotSpots)){
    distances[i,j] <- distance(hotSpots$s1[i],hotSpots$s2[i],hotSpots$s1[j],hotSpots$s2[j])
  }
}
hist(distances[upper.tri(distances)],breaks=100,xlab="Distance (km)")
```

This tells us that most hotspots are around 100km away from each other. Usually
trawls are located a lot closer to each other, usually in the range of several km
and there does not appear to be too many hotspots that close to each other.

We can also take a more statistical approach to this and turn this data into a variogram.
A variogram assesses the variance between sites nearby and the variance at sites more
distant from each other. What we often see is that we have low variance in sites close
to each other (which would indicate that the change to catch another bunch of starry
ray is high) and higher variance in sites futher apart.

In this case, we don't have to work with the hotspot data and we can just use the entire
dataset of overlap data and put the densities from the survey into the equation.
We have to make use of UTM coordinates as the variogram uses absolute distance.

```
overlapData     <- cbind(overlapData,coordinates(grd)[an(rownames(overlapData)),])
#- Project the data
UTM             <- project(cbind(overlapData$s1,overlapData$s2), "+proj=utm +zone=31U ellps=WGS84")
overlapData$Xkm <- UTM[,1]/1000
overlapData$Ykm <- UTM[,2]/1000

#- Convert into a SpatialPointsDataFrame as that is the input to the variogram function
spOverlap       <- SpatialPoints(data.frame(s1=overlapData$Xkm,s2=overlapData$Ykm))
spOverlap       <- as(spOverlap,"SpatialPointsDataFrame")
spOverlap@data  <- overlapData

#- Calculate the variogram and have a look
vO              <- variogram(propSurvey ~ s1+s2,data=spOverlap)
plot(vO)

#- We should do the same for the fishery
fisheryData     <- subset(grd@data,grd@data$inNS == 1 & propeffort>0)
fisheryData     <- cbind(fisheryData,coordinates(grd)[an(rownames(fisheryData)),])

#- Project the data
UTM             <- project(cbind(fisheryData$s1,fisheryData$s2), "+proj=utm +zone=31U ellps=WGS84")
fisheryData$Xkm <- UTM[,1]/1000
fisheryData$Ykm <- UTM[,2]/1000

#- Convert into a SpatialPointsDataFrame as that is the input to the variogram function
spFishery       <- SpatialPoints(data.frame(s1=fisheryData$Xkm,s2=fisheryData$Ykm))
spFishery       <- as(spFishery,"SpatialPointsDataFrame")
spFishery@data  <- fisheryData

#- Calculate the variogram and have a look
vF              <- variogram(propeffort ~ s1+s2,data=spFishery)
plot(vF)
```

### Exercise 2 ###
  1. At what distance are starry ray densities correlated in space
  2. And how about that for the fishing fleet
  3. What does this tell you?

All in all, this analyses has clear flaws. We know that the starry ray data is
very patchy. We know that it is likely that the starry rays are distributed on particular
habitat types (e.g. depth) and we know that the fishing data is substantially auto-correlated.
As such, the analyses above is a nice exploration of the data, but not quite
the statistical analyses we want to do if we were to write a manuscript! So, let's
go there now. It will become a little harder on the statistics but we'll try to
pull you through.



### Depth data
We try to also add depth to the model and we prepare the data to be able to do
so here. We have depth for many but not all hauls in the full cpue set.
The maximum fishing depth for IBTS standard stations in the North Sea is 200 m.
and in Division IIIa 250 m. However, there are some hauls taken at depths deeper
than 300 m. and we exclude those. The missing values are indicated by a value of -9,
and these have to be transformed into NAs.
```
summary(full_cpue$Depth)
full_cpue       <- full_cpue[full_cpue$Depth < 300,]
full_cpue[which(full_cpue$Depth ==-9),"Depth"] <- NA
summary(full_cpue$Depth)
```

Given that the depth for a given location does not change much over the years,
we use a generalized additive model to model a depth map, and to predict depths
for those hauls where depth is missing. Using the depth in INLA requires that
the depth is binned. We use 2 m depth bins.

```
depthmodel  <- gam(Depth ~ te(Xkm,Ykm,k=20), data=full_cpue[!duplicated(full_cpue$haulCode),])
summary(depthmodel)
gam.check(depthmodel)
plot(depthmodel)
full_cpue[which(is.na(full_cpue$Depth)),"Depth"] <-predict(depthmodel,newdata= full_cpue[is.na(full_cpue$Depth),])
full_cpue$Depth <- round(full_cpue$Depth/2,0)*2
```
The resulting depth map can be seen by plotting the fitted values of the depth
model at each observations.

```
require(fields)
Xkms      <- full_cpue[!duplicated(full_cpue$haulCode),]$Xkm
Ykms      <- full_cpue[!duplicated(full_cpue$haulCode),]$Ykm
preds     <- predict(depthmodel,newdata= data.frame(Xkm=Xkms,Ykm=Ykms ))

plot(Xkms,Ykms, pch=20,
col=rev(tim.colors(15, alpha = 1))[cut(preds,20)],
xlab= "Easting (km)", ylab="Northing (km)")
```

## 5. Statistical model for survey and vms data combined


