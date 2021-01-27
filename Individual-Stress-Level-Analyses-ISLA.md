# Introduction

The economic importance of specific fishing grounds to fishers varies within a fleet. To capture this variation and understand how dependent fishers are to an area we use the individual stress level analysis. We calculate the proportion of income coming from a specific area at the individual level and show the distribution of the individual stress level for the fleet considered. The stress level can be given for different groups (home harbours, vessel size, main gear), helping decision maker understand the sensitivity of closing particular areas and identify the part of the fishery impacted by their decision.

# Closing an area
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
# Quantifying historical importance to fisheries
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

# Identifying who will be impacted
Now we have a global vision of the historical use of the proposed area closure by the entire fishery. This gives us an average overview that is a useful starting point. Next we want to understand how the impact will be distributed in the fishery, will there be some disproportionate losers that will need extra attention during the negotiations?

```
# first lets look at the number of vessels impacted

# then the gears impacted

```
### Exercise 2 ###
  1. Are there vessel lengths that are more or less impacted than others? 
  2. What is the proportion of vessels impacted?
  3. Which species/targeted fishery are caught in the area?

## Further reading