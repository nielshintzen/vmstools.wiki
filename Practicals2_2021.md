# Practical a2: Aggregation of fishing #

## Introduction ##
Swept Area Ratios for bottom gears are often calculated to quantify the impact on
the benthic community. We demonstrate how to easily calculate SARs but also look
at the location and intensity of fishing within ICES rectangles using a statistical
approach. We use the underlying distribution of fishing intensity to more appropriately
predict small scale (within an ICES rectangle) distribution of fishing under changes in effort.

## Workflow ##
In this tutorial we will be working on the following items:
1. Estimate how much area is being swept within a fishing trip
2. Convert that swept area to swept-area-ratios
3. Look at the swept-area-ratio distribution in space and time
4. Predict swept-area-ratios under a change in effort

## 1. Estimate how much area is being swept within a fishing trip ##
We start working from the embedded VMS and logbook data in the vmstools package. We
have to link both VMS and Logbook data as we need to get information on the type
of gear that is being used. For now, we skip over all the cleaning of the data etc
as we demonstrated under [Pi2: Cleaning and processing the VMS and logbook data](Practicals2)
and we head straight into converting VMS pings into swept-area estimates. Since
this analyses focusses on gears that fish actively with bottom gear, we have to
exclude other gear types.

```
library(vmstools)
data(tacsat); data(eflalo)

tacsatp <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]

#- Let's create a simple table of the gear types that we have in our data
table(tacsatp$LE_GEAR)

#- Select only bottom trawl gears
tacsatp <- subset(tacsatp,LE_GEAR %in% c("DRB","OTB","TBB"))
```

Calculating the swept area associated with each VMS ping is rather straight forward.
We need to account for gear width, the speed at which trawling takes place, and the
duration each VMS ping is supposed to represent. Speed is given in the VMS data itself,
duration can be calculated using the 'intervalTacsat' function as shown in [Pi2: Cleaning and processing the VMS and logbook data](Practicals2), so
we only need to calculate gear width. A key piece of literature on gear dimensions
is this [paper](https://academic.oup.com/icesjms/article/73/suppl_1/i27/2573989?login=true)
and we will be using a lot of that information here in this practical.
Especially, take a look at table 4 and figure 6 from that paper!

One of the first things we need to do is to assign one of these 'Benthis metiers' to our data.
The project in which these gear-width relationships were establishes was called the 'Benthis'
project and hence the addition to the metier reference. With help of these metiers
we can estimate gear width. If, however, you have information on gear width obtained
in a different way, or if it's registered in the logbooks, it may be advisable to use
that information.

```
#- See table 4 in the paper by Eigaard et al. 2015
#  Since there is only 1 DRB listed, assigning Benthis metier is straight forward
tacsatp$BEN_MET <- NA
tacsatp$BEN_MET[which(tacsatp$LE_GEAR == "DRB")] <- "DRB_MOL"
```

For TBB it's a little more complicated and we need to know what the main target species is.
We're taking a bit of a short-cut here and it's advisable to do this more accurate while working
with your own data. We try to find the main target species within each trip of the
TBB gears and the assign Benthis metier accordingly. We do the same for the OTB trips.
For the TBB gears we only have to look at the most dominant species in the catch. It's either a
shrimp, a mollusc or a flatfish. For ottertrawlers we take a larger shortcut as we don't
want to spend too much time in this practical on defining metiers (different course!).

```
#- First the TBB
res             <- subset(eflalo,FT_REF %in% subset(tacsatp,LE_GEAR == "TBB")$FT_REF)
targetSpecTBB   <- unlist(lapply(split(res[,grep("LE_KG_",colnames(res))],res$FT_REF),function(x){rev(names(sort(colSums(x,na.rm=T))))[1]}))
res             <- merge(res,cbind(LE_SPEC=targetSpecTBB,FT_REF=names(targetSpecTBB)),by="FT_REF",all=T)
table(targetSpecTBB)
MOLtrips        <- unique(res$FT_REF[which(res$LE_SPEC %in% c("LE_KG_ELE","LE_KG_CRE","LE_KG_NEP"))])
CSHtrips        <- unique(res$FT_REF[which(res$LE_SPEC == c("LE_KG_CSH"))])
FLATtrips       <- unique(res$FT_REF[which(!res$FT_REF %in% c(MOLtrips,CSHtrips))])

tacsatp$BEN_MET[which(tacsatp$FT_REF %in% MOLtrips)]  <- "TBB_MOL"
tacsatp$BEN_MET[which(tacsatp$FT_REF %in% CSHtrips)]  <- "TBB_CRU"
tacsatp$BEN_MET[which(tacsatp$FT_REF %in% FLATtrips)] <- "TBB_DMF"

#- Second the OTB (this is much more complicated group, and we really take a shortcut here)
res             <- subset(eflalo,FT_REF %in% subset(tacsatp,LE_GEAR == "OTB")$FT_REF)
targetSpecOTB   <- unlist(lapply(split(res[,grep("LE_KG_",colnames(res))],res$FT_REF),function(x){rev(names(sort(colSums(x,na.rm=T))))[1]}))
res             <- merge(res,cbind(LE_SPEC=targetSpecOTB,FT_REF=names(targetSpecOTB)),by="FT_REF",all=T)
table(targetSpecOTB)
PELtrips        <- unique(res$FT_REF[which(res$LE_SPEC %in% c("LE_KG_JAX","LE_KG_MAC"))])
NEPtrips        <- unique(res$FT_REF[which(res$LE_SPEC == c("LE_KG_NEP"))])
DEMtrips        <- unique(res$FT_REF[which(!res$FT_REF %in% c(PELtrips,NEPtrips))])

tacsatp$BEN_MET[which(tacsatp$FT_REF %in% PELtrips)]  <- "OT_SPF"
tacsatp$BEN_MET[which(tacsatp$FT_REF %in% NEPtrips)]  <- "OT_CRU"
tacsatp$BEN_MET[which(tacsatp$FT_REF %in% DEMtrips)]  <- "OT_DMF"
```

Now that we have identified the metiers, we can calculate gear width. Let me lift table
4 directly into the workflow here.

```
#- Benthis conversion table
gearWidthParams <- rbind( c("OT_CRU",         a=5.1039,   b=0.4690, unit="VE_KW",   av=78.92,   propSubSurf=0.321),
                          c("OT_DMF",         a=9.6054,   b=0.4337, unit="VE_KW",   av=105.47,  propSubSurf=0.078),
                          c("OT_MIX",         a=10.6608,  b=0.2921, unit="VE_KW",   av=61.37,   propSubSurf=0.147),
                          c("OT_MIX_NEP",     a=3.927278, b=35.8254,unit="VE_LEN",  av=105.12,  propSubSurf=0.292),
                          c("OT_MIX_CRU",     a=37.5272,  b=0.149,  unit="VE_KW",   av=105.12,  propSubSurf=0.292),
                          c("OT_MIX_DMF_BEN", a=3.2141,   b=77.9812,unit="VE_LEN",  av=156.31,  propSubSurf=0.086),
                          c("OT_MIX_DMF_PEL", a=6.6371,   b=0.7706, unit="VE_LENP", av=76.21,   propSubSurf=0.22),
                          c("OT_MIX_CRU_DMF", a=3.9273,   b=35.8254,unit="VE_LEN",  av=113.96,  propSubSurf=0.229),
                          c("OT_SPF",         a=0.9652,   b=68.3890,unit="VE_LEN",  av=101.58,  propSubSurf=0.028),
                          c("TBB_CRU",        a=1.4812,   b=0.4578, unit="VE_KW",   av=17.15,   propSubSurf=0.522),
                          c("TBB_DMF",        a=0.6601,   b=0.5078, unit="VE_KW",   av=20.28,   propSubSurf=1),
                          c("TBB_MOL",        a=0.9530,   b=0.7094, unit="VE_LENP", av=4.93,    propSubSurf=1),
                          c("DRB_MOL",        a=0.3142,   b=1.2454, unit="VE_LENP", av=16.97,   propSubSurf=1),
                          c("SDN_DMF",        a=1948.8347,b=0.2363, unit="VE_ABS",  av=6536.64, propSubSurf=0.05),
                          c("SSC_DMF",        a=4461.2700,b=0.1176, unit="VE_ABS",  av=6454.21, propSubSurf=0.14))
gearWidthParams <- data.frame(gearWidthParams,stringsAsFactors=FALSE)
colnames(gearWidthParams)[1]  <- "BEN_MET"
gearWidthParams$a             <- an(gearWidthParams$a)
gearWidthParams$b             <- an(gearWidthParams$b)
gearWidthParams$av            <- an(gearWidthParams$av)
gearWidthParams$propSubSurf   <- an(gearWidthParams$propSubSurf)
```

Then merge this table to our tacsat data, calculate gear width and calculate interval
time and we are set to go to calculate the swept areas for each VMS ping! If you
had a closer look at the table however it indicates that we either need vessel
KW or vessel length. Let's get those too from the logbook data and make sure we assign the correct
formula to calculate gear width.

```
tacsatp$VE_LEN  <- eflalo$VE_LEN[match(tacsatp$FT_REF,eflalo$FT_REF)]
tacsatp$VE_KW   <- eflalo$VE_KW[match(tacsatp$FT_REF,eflalo$FT_REF)]
tacsatp         <- merge(tacsatp,gearWidthParams,by="BEN_MET",all.x=TRUE)
tacsatp         <- intervalTacsat(tacsatp,level="trip",fill.na=T)

idxKW           <- which(tacsatp$unit == "VE_KW")
idxLEN          <- which(tacsatp$unit == "VE_LEN")
idxLENP         <- which(tacsatp$unit == "VE_LENP")

tacsatp$LE_WIDTH<- NA
tacsatp$LE_WIDTH[idxKW]   <- (tacsatp$a * tacsatp$VE_KW ^ tacsatp$b)[idxKW]
tacsatp$LE_WIDTH[idxLEN]  <- (tacsatp$a * tacsatp$VE_LEN + tacsatp$b)[idxLEN]
tacsatp$LE_WIDTH[idxLENP] <- (tacsatp$a * tacsatp$VE_LEN ^ tacsatp$b)[idxLENP]
```

Ok, all set to go, one more line to calculate swept areas! I'm going to call this 'LE_SURF'
as it refers to the total surface area swept. I'm also going to derive the total subsurface area swept
which is the part of the seafloor that gets penetrated a bit deeper.

```
tacsatp$LE_SURF           <- tacsatp$SI_SP * 1.852 * tacsatp$INTV/60 * tacsatp$LE_WIDTH/1000
tacsatp$LE_SUBSURF        <- tacsatp$LE_SURF * tacsatp$propSubSurf
```

### Exercise 1 ###
  1. As it turns out, there are a number of records without a LE_SURF or LE_SUBSURF.
     Find out why, and find a solution how to solve this
  2. What is the average area swept within a TBB_DMF trip. How many soccerfields are we talking then?
  
<details><summary>Show answer</summary>
<p>

  1. Missing records of LE_SURF and LE_SUBSURF

```
idx <- which(is.na(tacsatp$LE_SURF) | is.na(tacsatp$LE_SUBSURF))
head(tacsatp[idx,])
#- Apparently, speed is NA in these columns, we'll try to fix that first
tacsatp <- sortTacsat(tacsatp)
SI_SPCA <- calculateSpeed(tacsatp,level="vessel")$SI_SPCA
#- Let's overwrite the speeds where we have NAs
naSP    <- which(is.na(tacsatp$SI_SP))
tacsatp$SI_SP[naSP] <- SI_SPCA[naSP]
#- Still have ~9000 left, but that is a lot less than >18.000 I had before
```

  2. Calculate the average area swept

```
#- Let's apply a quick and simple speed rule
tacsatFishing <- filterTacsat(tacsatp,st=c(4,8))
tacsatDMF     <- subset(tacsatFishing,BEN_MET == "TBB_DMF")
sweptByTrip   <- aggregate(tacsatDMF$LE_SURF,by=list(tacsatDMF$FT_REF),FUN=sum,na.rm=T)
#- The average boils down to roughly (depending on the type of speed rule used)
median(sweptByTrip$x)
#- Converting to soccerfields
median(sweptByTrip$x) / (0.105 * 0.065)
```

</p>
</details>

## 2. Convert that swept area to swept-area-ratios ##

To get to swept-area-ratios we need to aggregate the swept areas in a grid-cell and divide by
the gridcell surface. It's not more than that, but it takes some code to get there.

We start with defining a grid of a particular size (whatever you want, but usually smaller grids
make more sense than bigger grids). Followed by projecting our VMS data on top of the grid and
then summing the swept areas. Once we're finished with that, we have to calculate the surface area of
each of our grid cells and do the division. Finally, it's interesting to look at the distribution
of swept-area-ratios.
For info on creating grids, visit [Pi4: How to link VMS and logbook data to 'spatial' grids](Practicals4).

```
#- We will do this only for the TBB_DMF data as aggregating swept-areas usually only makes sense
#  on a gear-by-gear basis (not exclusively, but at least we know that the impact one gear type has is more
#  or less the same across vessels fishing with the same gear).

#- Get the TBB data and the boundaries of our grid
subtacsatp  <- subset(tacsatp,BEN_MET == "TBB_DMF")
xrange      <- range(pretty(range(quantile(subtacsatp$SI_LONG,probs=c(0.01,0.99))),20))
yrange      <- range(pretty(range(quantile(subtacsatp$SI_LATI,probs=c(0.01,0.99))),20))

#- Create the grid
grd         <- createGrid(xrange,yrange,resx=0.05,resy=0.025,type="SpatialGridDataFrame",exactBorder=T)

#- We have to convert our tacsat data to a SpatialPoints object to be able to project it onto the grid
spTacsat    <- SpatialPoints(data.frame(SI_LONG=subtacsatp$SI_LONG,SI_LATI=subtacsatp$SI_LATI))
subtacsatp$grID <- over(spTacsat,as(grd,"SpatialGrid"))

#- Now aggregate the swept areas in each grid cell
sumSWEPTGrid          <- aggregate(subtacsatp$LE_SURF,by=list(subtacsatp$grID),FUN=sum,na.rm=T)
colnames(sumSWEPTGrid)<- c("grID","LE_SURF")
surfaceGrid           <- surface(grd)
sumSWEPTGrid$surface  <- surfaceGrid@data$cellArea[sumSWEPTGrid$grID]
sumSWEPTGrid$SAR      <- sumSWEPTGrid$LE_SURF / sumSWEPTGrid$surface

hist(sumSWEPTGrid$SAR,breaks=100,xlab="Swept area ratios")
```

### Exercise 2 ###
  1. Let's quickly convert these to a map so we can visualize them
  2. There are some strange patterns in there, what is causing this and how would you fix that?

<details><summary>Show answer</summary>
<p>

  1. Converting into a map

```
grd@data$data[sumSWEPTGrid$grID] <- sumSWEPTGrid$SAR
spplot(grd,zcol=1)
```

  2. Strange patterns.
  These relate to the incidental very high SAR values in the maps that are quite isolated in space.
  Often that relates to mistakes in the data somewhere. So we have to see what is so unique
  in those records that have very high SAR values

```
idx     <- which(sumSWEPTGrid$SAR > 2)
#- Get the grid index value of grid cells with such high SAR values
grIDs   <- sumSWEPTGrid$grID[idx]
investTA<- subset(subtacsatp,grID %in% grIDs)
#- We should be looking at 3 things as those make up LE_SURF
# 1. trawling speed
# 2. gear width
# 3. interval time

par(mfrow=c(3,1))
hist(investTA$SI_SP)
hist(investTA$LE_WIDTH)
hist(investTA$INTV)
```

There surely are some speeds that cannot be considered to be trawling (speeds >8kn),
the gear width looks quite OK, the INTV however goes up to >5000 minutes, that is absolutely
outrageous. Those should be ~120min, perhaps double, but not beyond that point!!

</p>
</details>

## 3. Look at the swept-area-ratio distribution in space and time ##

So far, we've calculated swept-area-ratios on a relatively coarse spatial scale. We
worked with a grid that was still ~10km2 while we know from the literature that a
fishing ground is often ~1-2km in radius. To really study the aggregation of fishing, we
have to look at this at the appropriate spatial scale. So, we're going to zoom in!
To be able to handle this, we make a selection of fishing pings in one specific ICES rectangle,
to be 32F3 in this case as we have most of our records from the TBB_DMF fishing in that area.
  1. We will interpolate the data to have a registration every 25m (which is the
     median width of the gear according to the data)
  2. Then we will aggregate again our interpolated pings onto the grid,
  3. and create swept-area-ratio graphs for data we have.
  4. We are then going to look at the change in aggregation.
If you were to do this analyses for all ICES rectangles, you would also get it in space.
However, to save you some time, you can also catch up on this [paper](https://doi.org/10.1093/icesjms/fsy144).

```
#- 1. First we need to interpolate our data to be able to zoom in to the right scale
library(lubridate)
trips2keep    <- subtacsatp$FT_REF[which(ICESrectangle(subtacsatp)=="32F3" & month(subtacsatp$SI_DATIM)==9 & year(subtacsatp$SI_DATIM)==1801)]
subtacsatp    <- subset(subtacsatp,FT_REF %in% trips2keep)
tacsatpInt    <- interpolateTacsat(subtacsatp,interval=120,margin=12,res=1500,method="cHs",params=list(fm=0.45,distscale=20,sigline=0.2,st=c(4,8)))
#- This next step takes some time, go get a cup of coffee / tea / visit the restroom etc (because this takes quite long,
#  you can also take the file named Pa2_tacsatpInt.RData that contains the file tacsatpInt and continue from there).
# I've done the math that with an average speed of 6knots, it takes these vessels 8 seconds to trawl
# a full gridcell. So, in order to have an appropriate interpolation, I must get a new point every 8 sec.
# On an average interval rate of 115min, this means I need around 850 points for each interpolation.
tacsatpInt    <- interpolation2Tacsat(tacsatpInt,subtacsatp,npoints=850)

#- We create a grid approximately the size of 100m by 100m blocks
xrange      <- c(3,4)
yrange      <- c(51.5,52)
grd         <- createGrid(xrange,yrange,resx=0.00035,resy=0.00025,type="SpatialGridDataFrame",exactBorder=T)

#- 2. Project onto grid
spTacsat    <- SpatialPoints(data.frame(SI_LONG=tacsatpInt$SI_LONG,SI_LATI=tacsatpInt$SI_LATI))
tacsatpInt$grID <- over(spTacsat,as(grd,"SpatialGrid"))
```

In the example above, we calculated SAR. But in this case, since we zoomed in till the
width of the gear, we don't need SAR anymore, and we can just count the number of VMS pings
inside a specific gridcell.

Let's have a look at the distribution of fishing within this single month and ICES rectangle.
We turn this into a frequency distribution.

```
freq           <- table(tacsatpInt$grID)
grd@data[names(freq),1] <- freq
spplot(grd)
```

There are clearly some differences in the aggregation of fishing. If we were to chop this rectangle
into four equal pieces, the left-hand side would have much higher aggregation than the right-hand side.
Good this is that we can quantify that aspect. In the VMStools package there are two
functions, being 'estimateAggregation' and 'predictAggDistri'. We need them both.
The first one estimates the overdispersion in a count distribution where higher overdispersion
indicates higher degrees of aggregation (i.e. more clustered). If there is no overdispersion,
the fisheries may well be randomly distributed over space. If you want to dig into the material
a bit more, see [Practical 6](Practicals6) where we work out the theoretical foundation to this estimation.

We will now apply this method to our real data but we have to round the SARs to turn these
into count data. If we would had zoomed in to the spatial scale of a fishing gear, we could simply
have said that any (interpolated) ping in a grid cell equals a full fishing event (i.e. a SAR of 1).

```
#- Adding the coordinates of the gridcells first
topleft               <- subset(tacsatpInt,SI_LONG <= 3.5 & SI_LATI >  51.75)
bottomleft            <- subset(tacsatpInt,SI_LONG <= 3.5 & SI_LATI <= 51.75)
topright              <- subset(tacsatpInt,SI_LONG >  3.5 & SI_LATI >  51.75)
bottomright           <- subset(tacsatpInt,SI_LONG >  3.5 & SI_LATI <= 51.75)

estimateAggregation(table(table(topleft$grID)),     trustZeros=F)
estimateAggregation(table(table(bottomleft$grID)),  trustZeros=F)
estimateAggregation(table(table(topright$grID)),    trustZeros=F)
estimateAggregation(table(table(bottomright$grID)), trustZeros=F)
```

### 4. Predict swept-area-ratios under a change in effort ###

Because the data is aggregated, each grid cell has a specific chance to get trawled.
This also means that if effort increases, the spread of effort is not random over the
area but follows the chance of being trawled for each grid cell. The question is however,
what if we only increase effort by 1%, surely that won't result in an increase in number
of times trawled for each individual grid cell. This means that, although there are
grid cells that have the same chance to get trawled, may end up having different
realisations, i.e. different number of times they get trawled. We hence have to draw
a number of times a cell is trawled, and this is uncertain. We can repeat this exercise
and get some sort of bandwidth if we like.

To do this exercise, we need the aggregation parameter from the example above, and the average fishing intensity.
We call these size and mu. size equals mu divided by the aggregation parameter.

```
aggParam      <- 0.277 #topright
freqDF        <- matrix(table(table(topright$grID)),dimnames=list(names(table(table(topright$grID))),"Observed"))
```

There are no 0-observations in this dataset. We can add these in two different ways. We either count the number
of grid cells without an observation or we try to predict these from the >0 part of the
frequency distribution.

### Exercise 4 ###
  1. Predict the number of 0 observations in the topright part making use of the 'predictAggDistri' function
     (predictAggDistri(table(table(topright$grID)),trustZeros=F)) and if you would
     calculate them from the available grid cells in the topright square
  2. These two values are different. Why?
  
We take the second approach and hard-code that number in the frequency distribution that then
allows us to estimate this size and mu.

```
freqDF        <- rbind(matrix(278387,dimnames=list(0,"Observed")),freqDF)
mu            <- sum(freqDF * an(rownames(freqDF)))/sum(freqDF)
size          <- mu / aggParam
```

With that information we can generate new 'realisations' even if effort goes up.
We use the 'sample' function in R for that, and we assign it a chance that a specific
grid cell gets trawled. This probability is based on our historic observation.
To do this in practice, we give each grid cell a unique number and draw from the pool
of all available grid cell numbers, given their probability to get drawn. We can
now simply increase the effort to generate a new realisation.

```
ttr           <- table(topright$grID)
ttr0          <- rep(0,freqDF[1])
names(ttr0)   <- seq(-1,-1*length(ttr0),-1)
ttrall        <- c(ttr0,ttr)
#- Baseline scenario
resbl         <- sample(names(ttrall),size=sum(freqDF*an(rownames(freqDF))),    replace=T,prob=pnbinom(ttrall,size=mu/aggParam,mu=mu))
#- plus 10% extra effort scenario
res10         <- sample(names(ttrall),size=sum(freqDF*an(rownames(freqDF)))*1.1,replace=T,prob=pnbinom(ttrall,size=mu/aggParam,mu=mu))
```

### Exercise 5 ###
  1. Investigate how many gridcells were originally 0 times trawled and after the
     effort increase 1 times trawled
  2. Investigate how many gridcells were originally 1 times trawled and after the
     effort increase still 1 time trawled and how many 2 times trawled
  3. There is one key element missing in this analyses that would be very apparent
     in real data that has a big influence on this analyses. What is it?
     
If we are however mainly interested in the overall impact on SAR within an ICES rectangle,
we can be a bit quicker, more accurate and simpler! In some cases, we just want to
know how much the impact on the seafloor changes (e.g. in terms of unique habitat
trawled) irrespective of the exact location.

We can use the Negative Binomial distribution again to do that for us. We simple
draw the chance that a cell is 0, 1, 2 etc times trawled and multiply that with
the number of grid cells we have.

```
#- Calculate the unique habitat trawled under the baseline condition
sum(table(ttrall)[-1])

#- Same baseline conditions, but from a simulated dataset (so, in theory)
sum(round(dnbinom(1:10,size=size,mu=mu)*sum(freqDF))) # sum(freqDF) represents the total number of gridcells

#- Same aggregation, but with 10% higher effort
sum(round(dnbinom(1:10,size=(mu*1.1)/aggParam,mu=mu*1.1)*sum(freqDF)))

#- So, that is quite the increase in area trawled. A 10% increase in effort results in an increase of
(331436 - 311305)/311305*100
# percent in area trawled at least once
```