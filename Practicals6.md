# Practical 6: Calculating indicators #

## Socio-economic analysis of area closures ##

Let's assume that a large area of the North Sea will be closed to fishing because of alternative usage such as nature conservation (e.g. Natura 2000 areas), energy production (windmill parks or gaz/oil extraction), maritime transport, military activity, etc. 

```
library(vmstools)
# let's define an area of interest smack in our data
data(tacsat)
meanLat <- median(tacsat$SI_LATI)
meanLon <- median(tacsat$SI_LONG)
# make a polygon from it
closure <- lonLat2SFPolygons(lst=list(data.frame(SI_LONG=meanLon+c(-0.5,-0.5,0.5,0.5,-0.5),
                                       SI_LATI=meanLat+c(-0.25,0.25,0.25,-0.25,-0.25))))

closure <- st_as_sfc(list(closure))
st_crs(closure) <- 4326

# Plot the area  
X11()
data(europa)
plot(europa,col="grey",xlim=c(-4,10),ylim=c(48,62)); axis(1); axis(2)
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
tacsatp		  <- subset(tacsatp,SI_STATE == 1)

tacsatEflalo      <- splitAmongPings(tacsat=tacsatp,eflalo=eflalo,
variable="all",level=c("day","ICESrectangle","trip"),conserve=T)

# calculate the total value per ping and plot it
tacsatEflalo$LE_TOT_VAL <- rowSums(tacsatEflalo[grep("LE_EURO_",names(tacsatEflalo))],na.rm=T)

X11()
p <- plotTools(tacsatEflalo,level="gridcell",xlim=c(-5,10),ylim=c(48,62),zlim=NULL,log=F,gridcell=c(0.1,0.1),color=NULL,control.tacsat=list(clm="LE_TOT_VAL"))
p[[1]] + geom_sf(data=closure,aes(fill=1),colour="red",fill=NA)
```

So there is some fishing there but it doesn't seem to be the main fishing ground of the fleet. Now that we have a feel for it let's quantify the value of the area.

```
# identify the pings that fall in the area
# first you want to make sure that you are using the right projection for your data and your shapefile
pings  <- st_as_sf(tacsatEflalo,coords=c("SI_LONG","SI_LATI"))
st_crs(pings) <- 4326

# then see which points are in our closure
closePings <- st_over(pings,closure)

table(closePings,useNA="ifany")
```
So we have 941 fishing pings falling in the area, or about 3% of the total number of fishing pings!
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
### Exercise 1 ###
  1. Calculate the revenue in the closed area for the vessels > 24 m
  2. Is the area more fished during some months?
  3. Let's assume that you are interested in the total landings in KG, not revenue, can you tell how much is fished in the area?
  
### Individual analysis ###  
We now have a feel for the importance of the area for the fleet in terms of total revenue, what about individual fishers? The area is not very important all in all but it may be for some fishers
```
# because we look at individual fishers, we remove the "conserved" landings
tacsatEflalo      <- splitAmongPings(tacsat=tacsatp,eflalo=eflalo,
variable="all",level=c("day","ICESrectangle","trip"),conserve=F)
pings  <- st_as_sf(tacsatEflalo,coords=c("SI_LONG","SI_LATI"))
st_crs(pings) <- 4326

closePings <- st_over(pings,closure)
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
### Exercise 2 ###
  1. How many vessels fish more than 50% of their revenue in the area in 1800?
  2. What gear do they use?
  3. Which harbour do they land in?

## Estimating aggregation of fishing ##

The way fisheries aggregate determines how much they are affected by Natura 2000 areas and how much area they leave aside and remains untrawled. Nick Ellis and co-authors in 2014 published a paper on how
the aggregation behaviour of fisheries could be explained. They suggested three types of processes: a hit or miss, a random and an aggregated distribution. In this practical we will simulate all three of these, show them visually and
try to estimate the amount of aggregation in our example dataset.
We first start with visualizing the 3 different types of fisheries spatial use.

```
#Create a study-area (or simply a matrix where each gridcell represents some part of your study area)
SA <- matrix(0,nrow=100,ncol=100)
image(SA,xaxt="n",yaxt="n",xlab="Gridcell X",ylab="Gridcell Y")
axis(1,at=seq(0,1,length.out=100),labels=1:100)
axis(2,at=seq(0,1,length.out=100),labels=1:100)

#Option 1: fisheries is a matter of hitting or missing a specific spot
# In this case we assume that a fishermen can only hit an area at most once, and that each area as a 50% chance of getting trawled

par(mfrow=c(1,3))
bdat	<- rbinom(10000,size=1,prob=0.5)
SA[]  <- bdat
image(SA,xaxt="n",yaxt="n",xlab="Gridcell X",ylab="Gridcell Y",main="Binomial",col=rev(heat.colors(50)),zlim=c(0,10))
axis(1,at=seq(0,1,length.out=100),labels=1:100)
axis(2,at=seq(0,1,length.out=100),labels=1:100)
box()

#Option 2: a random process in selecting an area to fish describes the fishery
pdat  <- rpois(10000,lambda=0.5)
SA[]  <- pdat
image(SA,xaxt="n",yaxt="n",xlab="Gridcell X",ylab="Gridcell Y",main="Poisson",col=rev(heat.colors(50)),zlim=c(0,10))
axis(1,at=seq(0,1,length.out=100),labels=1:100)
axis(2,at=seq(0,1,length.out=100),labels=1:100)
box()

#Option 3: a fishery really selects specific hotspots to go out and fish
ndat  <- rnbinom(10000,size=0.1,mu=0.5)
SA[]  <- ndat
image(SA,xaxt="n",yaxt="n",xlab="Gridcell X",ylab="Gridcell Y",main="Negative Binomial",col=rev(heat.colors(50)),zlim=c(0,10))
axis(1,at=seq(0,1,length.out=100),labels=1:100)
axis(2,at=seq(0,1,length.out=100),labels=1:100)
box()
```

### Exercise 3 ###
  1. How much 'effort' is used in each of the 3 fishery types
  2. What is the area unfished in each of the 3 fishery types

The one thing we notice is this theoretical example is that there are no clusters of fishing, as we usually see. Hotspots are simply often clustered together. 
Generating such a pattern is not too complicated, but it involves getting some sort of spatial-correlation structure up and running. 
These authors provide supplemenatry material where do show how to do that: [Spatial correlation](http://onlinelibrary.wiley.com/doi/10.1111/biom.12227/full)

Let's have a look at our example data and see what kind of type we have there. There are a couple of steps we need to get through:
  1. Take a nice sample to play with
  2. Create a grid
  3. Put our VMS pings onto that grid
  4. Count the number of times grid cells have been trawled
  5. Fit each of these three distributions to that count data and see what type of aggregation we have

```
data(tacsat)
tacsat  <- sortTacsat(tacsat)

#Step 1
#- Take only 1 year of data
tacsat  <- subset(tacsat,format(tacsat$SI_DATIM,format="%Y")==1800)
#- Lets see in what ICES rectangle these positions are located
tacsat$LE_RECT  <- ICESrectangle(tacsat)
print(sort(table(tacsat$LE_RECT)))
tacsat  <- subset(tacsat,LE_RECT =="33F3")

#Step 2
#- Create a grid
resx    <- 1/100
resy    <- 1/100
ranges  <- ICESrectangle2LonLat("33F3",midpoint=T)
xrange  <- an(c(ranges[2]-0.5,ranges[2]+0.5))
yrange  <- an(c(ranges[1]-0.25,ranges[1]+0.25))
grd     <- createGrid(xrange,yrange,resx,resy)

#Step 3
#- Project our VMS pings onto the grid
sp      <- st_as_sf(tacsat,coords=c("SI_LONG","SI_LATI")) #Turn points into spatial points
tacsat$grID <- st_over(sp,grd)  # project points onto grid to see in what gridcell they belong

#Step 4
#- Make a count of the number of time specific gridcells are trawled
table(tacsat$grID)
#- Make a count of the number of times gridcells are trawled 0 - x times
table(table(tacsat$grID))
freq    <- matrix(table(table(tacsat$grID)),dimnames=list(names(table(table(tacsat$grID))),"Observed"))
freq    <- rbind(matrix(length(which(!1:10000 %in% unique(tacsat$grID))),dimnames=list(0,"Observed")),freq)

#Step 5
#- What would we have predicted given scenario 1, 2 or 3
binom   <- matrix(round(dbinom(0:6,size=1,prob=0.5)*sum(freq)),dimnames=list(0:6,"Binomial")) #Scenario 1
random  <- matrix(round(dpois(0:6,lambda=sum(freq[2:7])/sum(freq))*sum(freq)),dimnames=list(0:6,"Random")) #Scenario 2
aggre   <- matrix(round(dnbinom(0:6,size=(sum(freq[2:7])/sum(freq))/0.2,mu=sum(freq[2:7])/sum(freq))*sum(freq)),dimnames=list(0:6,"Aggregated")) #Scenario 3

comb    <- cbind(freq,binom,random,aggre)
barplot(t(comb),beside=T,col=1:4)
legend("topright",fill=1:4,legend=colnames(comb))

```

### Exercise 4 ###
  1. What is the value 0.2 doing in the 'aggre <- matr...' line? What does it represent?

Finally, let's find the real aggregation value

```
estimateAggregation(table(table(tacsat$grID)),trustZero=F)[2] #This is your aggregation parameter
res <- predictAggDistri(table(table(tacsat$grID)),trustZero=F)
barplot(t(predictAggDistri(table(table(tacsat$grID)),trustZeros=F)),beside=T,col=1:2)
legend("topright",fill=1:2,legend=c("Observed","Predicted"))
```


## Swept Area Ratios ##
In many 



### Exercise 5 ###
  1. Calculate the total area trawled by the TBB gears only (in 1800)
  2. Calculate the proportion of the total surface the TBB has trawled (in 1800)
  3. In how many grid cells was the trawling intensity > 1? (i.e. where has the area trawled exceeded the surface of the area)
  




