# Practical 6: Calculating indicators #

## Introduction ##
All of the main marine policy frameworks in Europe have adopted an ecosystem approach to  managing their anthropogenic activities and conserving their natural resources. For effective ecosystem-based management (EBM), indicators are required that describe the pressures affecting the ecosystem, the state of the ecosystem, and the response of managers. To implement EBM successfully it is also critical that we understand the links between these indicators, so that the policy objectives on the state of the ecosystem can be achieved by managing human pressures through an appropriate response.

The EU Data Collection Framework (DCF) standardizes three indicators to analyse fishing activity. They are summarised as follow:

  * DCF Indicator 5: Distribution of fishing activities. The spatial extent of fishing activity based on the total area of grids within which VMS records were obtained, each month;

  * DCF Indicator 6: Aggregation of fishing activities. The extent to which fishing activity is aggregated based on the total area of grids within which 90% of VMS records were obtained, each month.

  * DCF Indicator 7: Areas not impacted by mobile bottom gears. The area of seabed that has not been impacted by mobile bottom fishing gears in the last year. Could be reported annually and would state the total proportion of the area by depth strata in each marine region.

Although the definitions of these indicators have been around for some time already, and tools are even developed to calculate them, there is still room for alternative approaches.

Within this practical we will guide you through the simplest ways to calculate the indicators, and a home-made approach which allows for more flexibility.

In addition, socio-economic analysis of area closures can also be conducted using VMS and log-book data. This will be shown in a simple example.


### Some background on the indicators and their calculation ###
These indicators aggregate the tacsat point data into a gridded data frame using the functions mapGrid and vmsGridCreate, and therefore the resolution of the grid (cell size) must first be defined.

**DCF 5** calculates the total area of a grid of cells with fishing activity which is above a minimum threshold of number of pings or number of fishing hours (if the tacsat data contain a field with time interval between two points called SI\_INTV, then the threshold will be a minimal number of hours, otherwise it will be a minimal number of points). The area of each cell is calculated with the function 'surface', either via a fast and rough method using a trapezoid  approximation (option "Trapezoid"), or via a more precise but slow method using a Universal Transverse Mercator projection (option "UTM"). The first method is fine for big grids of small cell sizes, the second one is better for large cell sizes. This total fishing area is processed by month.

**DCF 6** also calculates the total area of a grid with fishing activity but keeps only 90% of the points by discarding the outer 10% of points (or any other specified percentage). It uses the function 'tacsatMCP' adapted from the 'aspace' library. This function draws a minimum convex polygon around the central points to keep. These points are then gridded and the total area of the cells is calculated with the 'surface' function with the same optional methods as DCF 5. The total fishing area is processed by month.

**DCF 7** calculates the total area of a specified polygon not impacted by mobile bottom gear. The tacsat data must, therefore, have first been merged with the logbooks in order to have a gear code (or others) for each VMS point. The indicator needs a list of gear codes to include as mobile bottom gears (if empty, all the points will be included). The specified area to be processed is a 'polygon shapefile'. This polygon (or group of polygons) is then clipped with the Europe polygon to be sure that the indicator won't include land in its area calculation. If no shapefile is defined, the area of the bounding box containing all the VMS points will be considered. The result is the area of the polygon, less the area of the grid where fishing activity occurs. The VMS pings are gridded with an optional threshold in either minimum of fishing hours or minimum number of points (see DCF 5). The area of each grid cell is calculated with the 'surface' function (see DCF 5 or DCF 6).


## Calculating indicators the easy way ##
Again, we have to start with the tacsat and eflalo data, make sure they are free from the easy-to-spot errors and link them up. As we do this for example purposes only, we skip the cleaning steps and move to linking the tacsat and eflalo datasets immediately.

```
#Load the data, merge the datasets together and assign gear to tacsatp
data(tacsat); data(eflalo)
tacsatp <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]

#In general, most of these indicators only make sense for bottom gears, so let's make a selection
gear <- c("OTB","PTB","TBB","OTM")
tacsatp <- subset(tacsatp,LE_GEAR %in% gear)

#Again, quick and dirty filtering activity
tacsatp <- filterTacsat(tacsatp,st = c(2, 6), hd = NULL, remDup = T)
tacsatp <- sortTacsat(tacsatp)

#Calculate the interval rate between pings
tacsatp <- intervalTacsat(tacsatp,level="trip",fill.na=TRUE)
tacsatp$SI_INTV <- tacsatp$INTV

#Define an area of interest (prevent having an influence of VMS pings in a completely different area)
spatBound <- list(x=c(-5,10),y=c(48,62)) #Spatial boundaries of approx the North Sea

#Just some code to select only those tacsat records which are within these boundaries
idxlon              <- which(tacsatp$SI_LONG >= spatBound$x[1] & tacsatp$SI_LONG <= spatBound$x[2])
idxlat              <- which(tacsatp$SI_LATI >= spatBound$y[1] & tacsatp$SI_LATI <= spatBound$y[2])
tacsatp             <- tacsatp[idxlon[which(idxlon %in% idxlat)],]

#Let's make a quick graph
X11()
plotTools(tacsatp,level="ICESrectangle",xlim=c(-5,10),ylim=c(48,62),zlim=NULL,log=FALSE,gridcell=c(0.1,0.05),color=NULL,control.tacsat=list(clm="SI_INTV"))

```

Ok, all the data has been cleaned, the interval rate has been calculated (optional, otherwise VMS pings will be taken as a measure) and roughly the North Sea area has been selected. Now onto calculating the indicators!

```
#Set a working directory where the files will be written to disk
setwd("./tmpTacsat/")
ind5                <- indicators( indicatorNum=5,
tacsatp,
minThreshold=0, # percentage of points to be included in the Minimal Convex Polygon
cellresX=0.1,
cellresY=0.05,
calcAreaMethod="Trapezoid",
plotMapTF=T,
exportTableName="indicator5_01005",
exportGridName="indicator5_01005")
print(ind5)

#Let's change the resolution of the calculated grid and see how the indicator values change
ind5_2                <- indicators( indicatorNum=5,
tacsatp,
minThreshold=0, # percentage of points to be included in the Minimal Convex Polygon
cellresX=0.05,
cellresY=0.025,
calcAreaMethod="Trapezoid",
plotMapTF=T,
exportTableName="",
exportGridName="")

cbind(ind5,ind5_2)
```

That was DCF indicator number 5, and changing the resolution made quite a change. Let's move on to indicator number 6 and 7.

```
library(adehabitat)
#If it doesn't work:
# install.packages("adehabitat",repos=getOption("repos"))

ind6 <- indicators(indicatorNum=6,
tacsatp,
pctThreshold=90,
cellresX=0.01,
cellresY=0.05,
calcAreaMethod="Trapezoid",
plotMapTF=TRUE,
exportTableName="",
exportGridName="")

#And now indicator number 7
X11()
ind7 <- indicators(indicatorNum=7,
tacsatp,
ltGear=c("TBB","OTB"),
inShapeArea="",
cellresX=0.01,
cellresY=0.05,
calcAreaMethod="Trapezoid",
minThreshold=0,
plotMapTF=TRUE,
exportGridName="")
```

For most of you these calculations will be taking place in a 'black box'. This doesn't mean you cannot use them.  Read the help files carefully and we encourange you to look at the code, which is the real beauty of R and Open Source.  If you want to compare indicator values across nations, where the assumptions on how to calculate aren't clear, this might serve you well enough.

However, if you want or need full control, you might be better off calculating these indicators by yourself. Find [here](DIY indicators) some instructions on how to get started!


### Exercise 1 ###
  1. Calculate the total area trawled by the TBB gears only (in 1800)
  2. Calculate the proportion of the total surface the TBB has trawled (in 1800)
  3. In how many grid cells was the trawling intensity > 1? (i.e. where has the area trawled exceeded the surface of the area)
  

## Socio-economic analysis of area closures ##

Let's assume that a large area of the North Sea will be closed to fishing because of alternative usage such as nature conservation (e.g. Natura 2000 areas), energy production (windmill parks or gaz/oil extraction), maritime transport, military activity, etc. 

```
library(vmstools)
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
Now we have an area that should be closed to fisheries, during the negotiation process the value of the area for the fishing fleet will be a key point. Is the area important for fisheries?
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

tacsatEflalo      <- splitAmongPings(tacsat=tacsatp,eflalo=eflalo,
variable="all",level="day",conserve=T)

# calculate the total value per ping and plot it
tacsatEflalo$LE_TOT_VAL <- rowSums(tacsatEflalo[grep("LE_EURO_",names(tacsatEflalo))],na.rm=T)

X11()
plotTools(tacsatEflalo,level="gridcell",xlim=c(-5,10),ylim=c(48,62),zlim=NULL,log=F,gridcell=c(0.1,0.1),color=NULL,control.tacsat=list(clm="LE_TOT_VAL"))
plot(closure,border="red",add=T)
```

So there is some fishing there but it doesn't seem to be the main fishing ground of the fleet. Now that we have a feel for it let's quantify the value of the area.

```
# identify the pings that fall in the area
# first you want to make sure that you are using the right projection for your data and your shapefile
pings  <- SpatialPoints(tacsatEflalo[c('SI_LONG','SI_LATI')],proj4string=CRS("+proj=longlat +ellps=WGS84"))
proj4string(closure) <- CRS("+proj=longlat +ellps=WGS84") 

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
r+geom_bar(bin=1,aes(fill=closed)) + ylab("EURO")
```
The next step is to identify who will be impacted by the closure
```
# we can easily look at it by gear

aggregate(tacsatEflalo["LE_TOT_VAL"],by=list(closed=tacsatEflalo$closed,LE_GEAR=tacsatEflalo$LE_GEAR),FUN=sum,na.rm=T)

# and also plot it by gear
r <- ggplot(subset(tacsatEflalo,closed=="TRUE"),aes(x=LE_GEAR,weight=LE_TOT_VAL))
r+geom_bar(bin=1,aes(fill=LE_GEAR)) + ylab("EURO")
```
### Exercise 2 ###
  1. Calculate the revenue in the closed area for the vessels > 24 m
  2. Is the area more fished during some months?
  3. Let's assume that you are interested in the total landings in KG, not revenue, can you tell how much is fished in the area?
  
### Individual analysis ###  
We now have a feel for the importance of the area for the fleet in terms of total revenue, what about individual fishers? The area is not very important all in all but it may be for some fishers
```
# because we look at individual fishers, we remove the "conserved" landings
tacsatEflalo      <- splitAmongPings(tacsat=tacsatp,eflalo=eflalo,
variable="all",level="day",conserve=F)
pings  <- SpatialPoints(tacsatEflalo[c('SI_LONG','SI_LATI')],proj4string=CRS("+proj=longlat +ellps=WGS84"))
proj4string(closure) <- CRS("+proj=longlat +ellps=WGS84") 

closePings <- over(pings,closure)
tacsatEflalo$closed <- as.factor(!is.na(closePings))

tacsatEflalo$SI_YEAR <- as.factor(year(tacsatEflalo$SI_DATIM))


# we recalculate the total value per ping
tacsatEflalo$LE_TOT_VAL <- rowSums(tacsatEflalo[grep("LE_EURO_",names(tacsatEflalo))],na.rm=T)

# for each point we calculate the proportion of the vessel revenue
tacsatEflalo <- within(tacsatEflalo,{valPerc <- LE_TOT_VAL/ave(LE_TOT_VAL,VE_REF,SI_YEAR,FUN=sum)*100})

# We can then aggregate the value and only keep the part from the closed areas
IndAnalysis <- aggregate(tacsatEflalo["valPerc"],by=list(closed=tacsatEflalo$closed,SI_YEAR=tacsatEflalo$SI_YEAR,VE_REF=tacsatEflalo$VE_REF),FUN=sum,na.rm=T)

IndAnalysis <- subset(IndAnalysis,closed=="TRUE")


plotISLA <- function(data,Var,breaks=c(-.1,0,10,20,30,40,50,75,100)){
      labs <- c("0",paste(">",breaks[2:(length(breaks)-2)],"-",breaks[3:(length(breaks)-1)],sep=""),paste(">",breaks[length(breaks)-1],sep=""))
      
      data$stressVar <- cut(data[,Var],breaks=breaks,labels=labs)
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

