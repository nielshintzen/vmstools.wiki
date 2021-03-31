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
yrange        <- range(pretty(range(full_cpue$ShootLat),11))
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

<details><summary>Show answer</summary>
<p>

 
```
# Sum the propSurvey data cummulative and see where it crosses the 50% mark. 
# That is the point you cross-check with the propeffort column.
prop50 <- which((cumsum(overlapData$propSurvey)/2)>0.5)[1]
cumsum(overlapData$propeffort)[prop50]
```
</p>
</details>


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
require(gstat)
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


<details><summary>Show answer</summary>
<p>
 
```
#1. Look at the variogram of the propSurvey dataset
plot(vO); print(vO)
#2. This peaks at a distance of around 130km
plot(vF); print(vF)
#3. This peaks at a distance of around 160km
# Probably that there is some other factor that explains why there is such high correlation. 
# It may be hard to believe that fisheries are correlated over a 160km range!
```
</p>
</details>

All in all, this analyses has clear flaws. We know that the starry ray data is
very patchy. We know that it is likely that the starry rays are distributed on particular
habitat types and we know that the fishing data is substantially auto-correlated.
As such, the analyses above is a nice exploration of the data, but not quite
the statistical analyses we want to do if we were to write a manuscript! So, let's
go there now. It will become a little harder on the statistics but we'll try to
pull you through.

## 5. Statistical model for survey and vms data combined

In the remainder of this practical, we will setup a full spatial statistical model.
We make use of the [R-INLA framework](https://www.r-inla.org/home). This framework
is not simple to use, but it's superior to most other packages around. It allows
you to fit normal linear regression, glms, mixed models and all sorts of correlation
structures such as spatial and time correlation. And... all in combination with
each other. To date, there is no other R package that natively incorporates all these
options while there are some TMB packages around that can do quite a few of these.
If the analyses below is really your cup of tea, note that ICES runs another
[course](https://www.ices.dk/events/Training/Pages/spatial_models.aspx) on using
INLA. As well, it may be worthwile to skim through this [paper](https://academic.oup.com/icesjms/advance-article/doi/10.1093/icesjms/fsaa207/6026099?login=true).

The following steps will be taken.
  1. We create a simple model to predict depth for all our observations from the
  information we hold on the surveys
  2. We combine our survey and fisheries data into one dataset. For the surveys,
  the explanatory variable is the 'numbers per haul' while for the VMS it will be
  the 'number of pings' inside a specified grid cell
  3. We add the grid cells that are not covered by data as these 'missing data' are
  equally important in model fitting
  4. We limit our spatial extend to just the distribution of the survey data
  5. We setup the INLA spatial model with all key aspects involved
  6. We briefly analyse the output


### 1. Depth data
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

### 2. Combine survey and fisheries data ###

We take the subsetted tacsat data we used above but now limit ourselves to just
the September month and pings with interval of 114/116 minutes so we can assume
a ping represents the same amount of effort. This saves us from using an offset.
Because of time constraints, we will lumb a lot of data together. This is not
exactly the best way forward, but in this way we are able to show you the entire
workflow which can then be optimized to reflect more biological realism.

```
library(lubridate)
subtacsat$SI_DATIM  <- subtacsat$SI_DATIM + years(201) #- Adding a couple of years to bring it in line with the survey data
subtacsat           <- subset(subtacsat,month(subtacsat$SI_DATIM)==9 & subtacsat$INTV %in% c(114,116))
subtacsat$pings     <- 1
subtacsat$Year      <- year(subtacsat$SI_DATIM)
subtacsat$ShootLong <- subtacsat$SI_LONG
subtacsat$ShootLat  <- subtacsat$SI_LATI
subtacsat$Gear      <- subtacsat$LE_GEAR

fishery             <- aggregate(pings ~ ShootLong + ShootLat,data=subtacsat,FUN="sum")
fishery$Set         <- "fishery"
colnames(fishery)[3]<- "y"

surveys             <- aggregate(NoPerHaul ~ ShootLong + ShootLat,data=full_cpue,FUN="sum")
surveys$Set         <- "survey"
colnames(surveys)[3]<- "y"
```

We can aggregate this data on the grid that we defined before. This allows us
now to get some sort of count data for both the survey and the fishery data. Modelling
this kind of data as count data is generally easier than working with continous data.
Next to this,

```
combdata            <- rbind(fishery,surveys)
spCombdata          <- SpatialPoints(data.frame(SI_LONG=combdata$ShootLong,SI_LATI=combdata$ShootLat))
combdata$grID       <- over(spCombdata,as(grd,"SpatialGrid"))

aggdata             <- aggregate(y ~ Set + grID,combdata,FUN="sum")
aggdata$ID          <- apply(aggdata[,c("Set","grID")],1,paste,collapse="_")
```

###  3. Add the grid cells outside observations ###

For many grid cells, we do not have observations, so we need to create the 0-observation
for those. That is what we execute below and then add this data to the survey and
fisheries data.

```
covdat              <- expand.grid(Set=c("survey","fishery"),grID=which(grd@data$inNS==1))
covdat$ID           <- apply(covdat[,c("Set","grID")],1,paste,collapse="_")
covdat              <- covdat[which(!covdat$ID %in% aggdata$ID),]
covdat$y            <- 0  #all of these records are 0 by design

totdat              <- rbind(aggdata,covdat[,colnames(aggdata)])
totdat              <- cbind(totdat,coordinates(grd)[totdat$grID,])

UTM                 <- project(cbind(totdat$s1, totdat$s2), "+proj=utm +zone=31U ellps=WGS84")
totdat$Xkm          <- UTM[,1]/1000
totdat$Ykm          <- UTM[,2]/1000
#- Adding depth to the dataset
totdat$Depth        <- predict(depthmodel,newdata=totdat)

LocSurvey           <- subset(combdata,Set=="survey" & y > 0)
UTM                 <- project(cbind(LocSurvey$ShootLong, LocSurvey$ShootLat), "+proj=utm +zone=31U ellps=WGS84")
LocSurvey$Xkm       <- UTM[,1]/1000
LocSurvey$Ykm       <- UTM[,2]/1000
```

###  4. Limit spatial extend ###

For the statistical model, we need to define our study area. We could take the
entire North Sea, but given the vast amount of data, we suggest to focus here on
just the area associated with positive starry ray catches. We draw a line around
the outer ranges of all of the observations using a convex hull and drop all grid
cells that are outside this area.

```
library(INLA)
ConvHull            <- inla.nonconvex.hull(as.matrix(LocSurvey[,c("Xkm","Ykm")]), convex=-0.04, resolution=90)
#- Take data only inside the convex hull
spTotdat            <- SpatialPoints(data.frame(Xkm=totdat$Xkm,Ykm=totdat$Ykm))
inArea              <- over(spTotdat,lonLat2SpatialPolygons(SI_LONG=ConvHull$loc[,1],SI_LATI=ConvHull$loc[,2]))
totdat              <- totdat[which(inArea>0),]
```

###  5. Setup INLA spatial model ###

The code style used in INLA is not too different from the usual language used in
other R statistical packages. How we setup the data however is a bit different
and especially the way we deal with spatial correlation is markedly different.
This [book](https://www.highstat.com/index.php/beginner-s-guide-to-regression-models-with-spatial-and-temporal-correlation)
is a good introduction into INLA and how to operate it.
For an INLA model to run, we need a couple of things.
  1. A formula of the model we try to fit
  2. A way to organise the input data
  3. A mesh to account for either spatial or temporal (or both) correlation
  4. The call to fit the INLA model itself
  5. We briefly analyse the output

Unfortunately, from a practical point of view we need to re-order this slightly
because things will break othewise

#### 3. the Mesh ####
The mesh is a way to account for spatial or temporal correlation. In space it's
easiest to visualize. We create a whole bunch of triangles that are glued together
so it covers our study area. The triangles are a smart way to estimate the spatial
correlation. What you need to remember for now is that if you create smaller triangles
you get more precise estimates of spatial correlation, but your model runs a lot longer
too (and uses a LOT of RAM). If the triangles are too large, you won't be able to
estimate the spatial correlation very well. We've come up with a compromise here below.
From experience, we suggest a number of triangles between 500-1000 for now.
The spatial correlation for the survey data is however different from the spatial
correlation in the fishing data. For that reason, we are going to chop the spatial
correlation up in two sets, for which we create a mesh for set type.

```
mesh                <- inla.mesh.2d(boundary = ConvHull,  max.edge=c(50))
plot(mesh)
set.mesh            <- inla.mesh.1d(loc = c(1,2))
```

To speed up the calculation a bit, we reduce the data a bit through a random
sample of all the data.

```
smpl                <- sample(1:nrow(totdat),ceiling(0.1*nrow(totdat)),replace=F)
totdat              <- totdat[sort(smpl),]
Loc                 <- cbind(totdat$Xkm,totdat$Ykm)
```

We need to project our location data onto the mesh and create a so-called 'projection matrix'.
This is what 'A' becomes. Note that we take into account the differences between the
survey and fishery data in the group argument. INLA is so fast because it uses a
stochastic partial differential equation. We are not the course to learn the details
about this mathematical wonder, but we can of course use it. For now, what you need
to know is that we are going to assume a [mattern covariance function](https://en.wikipedia.org/wiki/Mat%C3%A9rn_covariance_function)
for the spatial correlation of our data.

```
A                   <- inla.spde.make.A(mesh  = mesh,
                        loc   = Loc,
                        group = an(af(totdat$Set)),
                        group.mesh = set.mesh)
#- Create the Stochastic Partial Differential Equation)
spde                <- inla.spde2.matern(mesh)
w.st                <- inla.spde.make.index('w',
                                            n.spde = spde$n.spde,
                                            n.group = 2)
```

#### 1. The formula ####

The formula is relatively simple. We have the explanatory variable named 'y', we
have the intercept, depth and the set as co-variates and then finally we add this
whole complex bit on the spatial correlation that starts with f(w,....).
We indicated before that we were to estimate two separate spatial correlation matrices
for the fishing and the survey data. This type of model is called 'exchangeable' in INLA
and the nice thing about it is that we get a measure of spatial correlation between the two.
And that was exactly what we were after in our previous data analyses: get an estimate
of overlap between the distribution of the fishing fleet with the distribution of the
starry ray population (as inferred from the survey data).

```
f1       <- formula(y ~ -1 + Intercept1 + Depth + Set + f(w, model = spde,group=w.group,control.group=list(model='exchangeable')))
```

#### 2. Organizing the data ####

INLA has quite a specific style to organise data. We've written a quick function
to help that process. However, if you want to do something markedly different from
the analyses we are doing here, doing a bit of reading in e.g. the Zuur et al. book
may be useful for you. Data inputs are called 'stacks'.

```
SF1      <- vmstools:::makeStackINLA(form=f1,data=totdat,projMats=list(A),spatFields=list(w.st),idxs=list(1:nrow(totdat)),distris=c("gamma"),tag='Fit')
```

#### 4. Running INLA ####

Time to finally run the model. We fit the data following a negative binomial distribution.
This is a distribution that can deal with quite a number of 0-observations but can
have some high densities in there as well. It is a distribution often used to fit
count data, but e.g. a Poisson or overdispersed Poisson are useful distributions too.
Usually, we fit a number of different models to simple see which ones fit best before
we proceed.
In INLA, you can also get a goodness of fit indicator, either being the DIC (Deviance
information criteria) or the WAIC (Watanabe-Akaike information criteria). Lower = better!

```
#- Takes about ~ 4min on a laptop
MOD      <- inla(f1,
                         family = "nbinomial",
                         data = inla.stack.data(SF1),
                         control.compute = list(dic = TRUE, waic = TRUE,openmp.strategy="large",config=TRUE),
                         control.predictor = list(A = inla.stack.A(SF1)))


```


####  5. Analyse the output ####

Let's look at how the model fitted to the data and what the spatial correlation
information tells us. Since it is a bayesian model, the indicators are a bit different
from the frequentist approach to statistics. For the co-variates, we just have to see
if the estimated parameter values do not include 0 in the 2.5% - 97.5% range for it to be considered significant.

```
summary(MOD)
```

So we see that none of our co-variates are significant because they all span the
negative to positive numerical range and as such, 0, is part of this interval.
A parameter estimate of 0 means that there is simply no relationship.
If we search for the 'groupRho' parameter it shows a value of around -0.35. This
means that these two are suggested to avoid each other (not a bad thing!). However,
this probably relates largely to the small overlap between the two datasets. Having
these models available now, we would usually go into model selection, checking of residuals
etc and then finally predict.
The easiest way in INLA to do this is to either fit all data we have (including all the zero's
in the entire North Sea), or add a full covariate dataset to the bottom of the data
we use to fit. We set the explanatory variable 'y' to NA and let INLA fill this value in.
We can get these values out as follows:

```
RowsData    <- inla.stack.index(SF1, tag='Fit')$data
mu          <- MOD$summary.fitted.values[RowsData, "mean"]
```

With the mean values for the survey and fishery data we can finally calculate the
spatial overlap in a more appropriate way following the procedure we undertook under section 3.



