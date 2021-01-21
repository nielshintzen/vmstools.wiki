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


## 3. Look at the swept-area-ratio distribution in space and time ##

So far, we've calculated swept-area-ratios on a relatively coarse spatial scale. We
worked with a grid that was still ~10km2 while we know from the literature that a
fishing ground is often ~1-2km in radius. To really study the aggregation of fishing, we
have to look at this at the appropriate spatial scale. So, we're going to zoom in!
To be able to handle this, we make a selection of fishing pings in one specific ICES rectangle,
to be 32F3 in this case as we have most of our records from the TBB_DMF fishing in that area.
  1. We will interpolate the data to have a registration every 100m (still 4x as big as the gear width, but
     we are going to cut some corners here as nobody brought a supercomputer to the course I think.
  2. Then we will aggregate again our interpolated pings onto the grid,
  3. and create swept-area-ratio graphs for the two years worth of data and month we have.
  4. We are then going to look at the change in aggregation in time.
If you were to do this analyses for all ICES rectangles, you would also get it in space.
However, to save you some time, you can also catch up on this [paper](https://doi.org/10.1093/icesjms/fsy144).

```
#- 1. First we need to interpolate our data to be able to zoom in to the right scale
trips2keep    <- subtacsatp$FT_REF[which(ICESrectangle(subtacsatp)=="32F3")]
subtacsatp    <- subset(subtacsatp,FT_REF %in% trips2keep)
tacsatpInt    <- interpolateTacsat(subtacsatp,interval=120,margin=12,res=1000,method="cHs",params=list(fm=0.45,distscale=20,sigline=0.2,st=c(4,8)))
#- This next step takes some time, go get a cup of coffee / tea / visit the restroom etc
tacsatpInt    <- interpolation2Tacsat(tacsatpInt,subtacsatp,npoints=200)

#- Re-calculate surface area
tacsatpInt$LE_WIDTH<- an(tacsatpInt$LE_WIDTH)
tacsatpInt$LE_SURF <- tacsatpInt$SI_SP * 1.852 * tacsatpInt$INTV/60 * tacsatpInt$LE_WIDTH/1000

#- We create a grid approximately the size of 100m by 100m blocks
xrange      <- c(3,4)
yrange      <- c(51.5,52)
grd         <- createGrid(xrange,yrange,resx=0.0015,resy=0.0009,type="SpatialGridDataFrame",exactBorder=T)

#- 2. Project onto grid
spTacsat    <- SpatialPoints(data.frame(SI_LONG=tacsatpInt$SI_LONG,SI_LATI=tacsatpInt$SI_LATI))
tacsatpInt$grID <- over(spTacsat,as(grd,"SpatialGrid"))
```

Now we have some options on how to sum these swept-areas across. I suggest we do this
only for the year 1801 and month August to October.

```
library(lubridate)
subtacsat             <- subset(tacsatpInt,month(tacsatpInt$SI_DATIM) %in% c(8,9,10) & year(tacsatpInt$SI_DATIM) == 1801)
sumSWEPTGrid          <- aggregate(subtacsat$LE_SURF,by=list(subtacsat$grID,month(subtacsat$SI_DATIM)),FUN=sum,na.rm=T)
colnames(sumSWEPTGrid)<- c("grID","Month","LE_SURF")
surfaceGrid           <- surface(grd)
sumSWEPTGrid$surface  <- surfaceGrid@data$cellArea[sumSWEPTGrid$grID]
sumSWEPTGrid$SAR      <- sumSWEPTGrid$LE_SURF / sumSWEPTGrid$surface




### 4. Predict swept-area-ratios under a change in effort ###