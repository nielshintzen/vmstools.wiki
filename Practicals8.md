# How to link VMS data with other spatial datasets #

## Introduction ##
The number of VMS data requests and analyses have gone up tremendously over the past years. The number of papers written on VMS analyses have followed this increase too. Many of them deal with issues like: how should you clean your data, how should you link VMS and logbook data, what grid size is best to use and also how to calculate your indicators. This already shows that although most of the tools are available, at the advisory level, no consensus has been reached as yet on how exactly to tackle these issues.

At the same time, VMS and logbook data are associated with confidentiality issues, which makes it much more difficult to combine datasets of different nations. Although VMStools presents a framework that can be applied by many different nations at exactly the same manner, also combined with the FishFrame database that might hold VMS data at some point, no such results have been reported yet.

Most of you are here however to do science, and contributing to the discussions outlined above might not be as satisfactory for you. Well, here is a challenge! So far, hardly any papers have discussed the relationship between VMS and covariates as temperature, seabed or wave height. Why not? Potentially because it is difficult to line all these different datasets up and do the statistics.

During this practical I'll show you how you can start exploring these interesting aspects, which was one of the core goals for developing VMStools in the first place: to quickly deal with the 'un-interesting stuff' of cleaning and linking and get to the explanatory relationships as soon as possible!

## Getting and preparing spatial data ##
One key requirement for spatial data is that it contains some sort of position identifier. This could be a shapefile / polygon or a longitude-latitude position (like the start or midpoint of a survey trawl).

In this practical we'll show how to link VMS data with such a shapefile (habitat) and with some phyto-plankton data.

### Link VMS with habitat map ###
The good thing about habitat (as in substrate) is that is doesn't change much over time. Once somebody has created a map, you can use it for quite some time and there is no need to update your code. Please now download the [HabitatMapsDissolved.zip](http://github.com/nielshintzen/vmstools/releases/), store it somewhere on your harddrive (somewhere easy, because you need to link to at later on) and unzip it!

The habitat map is a shapefile and we'll make some plots first to see what it is all about. Thereafter we'll link VMS points up with the habitats and show where most of e.g. the beam trawling has taken place.

```

#Find the path to your habitat map
path <- "C:/temp/HabitatsDissolved/HabitatsDissolved/" #(windows)
habitat <- st_read(paste(path,"ModelledSeabedHabitats_dissolve.shp",sep=""))

#We can simply plot it
X11()
plot(habitat) 

#- Due to changes in projection, some boundaries of polygons get mixed up and we need to fix this first
habitat <- st_make_valid(habitat)

#The way the file is constructed is that it has a column with substrate classification and a column with multi-polygons. So the first substrate in the dataset belongs to Coarse sediment, and coarse sediment is defined by in total 1004 individual polygons.
```

You might get puzzled by such complicated shapefiles but after a while you'll get a grip on how to handle them! Let's see if we can link VMS pings to substrate type. 

```

#Let's take an example point, e.g. lon,lat = 4.8,54.2. This should be located inside 'Mud to sandy mud'. However, we must be careful here, as the point will be inside more than 1 polygon of the dataset!
#First the easy and automated way
pnt <- c(4.8,54.2)
#Turn the point into a spatial point
spo <- st_point(pnt)
#Use the magic 'st_over' function to see in which polygon it is located
idx <- st_over(spo,habitat); print(idx)
habitat$substrate[idx]
```

That wasn't too difficult, and you didn't notice the polygon inside polygon issue at all. That is how nice these things can work. Note that you can have multiple points inside the st_point, but then its named an st_multipoint. 

Time to find some relationships. Let's take some beamtrawl fishers only and see what type of substrate they normally trawl. Do you have a gut-feeling already?

```

#Load the data, merge it, sort and filter and make a subset
data(tacsat);data(eflalo)
tacsatp <- mergeEflalo2Tacsat(eflalo,tacsat)
tacsatp$LE_GEAR <- eflalo$LE_GEAR[match(tacsatp$FT_REF,eflalo$FT_REF)]
tacsat  <- subset(tacsatp,LE_GEAR == "TBB")
tacsat  <- sortTacsat(tacsat)
tacsat  <- filterTacsat(tacsat,c(2,6),hd=NULL,remDup=T)

#All the preparation is done now, let's overlay these VMS points with the habitat map (I am interested in substrate)
spo     <- st_as_sf(tacsat,coords=c("SI_LONG","SI_LATI"))
st_crs(spo) <- 4326
idx     <- st_over(spo,habitat) #Get a cup of coffee, this might take a while...!
tacsat$SUBSTRATE <- habitat$substrate[idx]

table(tacsat$SUBSTRATE)
```

### Link VMS with phyto plankton map ###
Some datasets however, we'd like to link to VMS, change considerably over time. Think for example about seabirds following fishing vessels, the benthic community composition during a year or phytoplankton abundance in the North Sea. This requires us to 'over' the VMS and other datasets in both time and space. This is obviously different from the exercise above where we were only overlaying space.

As an example, we will use the phytoplankton distribution data that can be downloaded as [a34phy040616.txt](http://github.com/nielshintzen/vmstools/releases). Again, download it to a place from where you can easily read it in. This dataset only represents 2 weeks of data, and can therefore only be associated with 2 weeks of VMS pings too! Let's get started!

```

#Only use the VMS data in this instance
data(tacsat)
tacsat <- sortTacsat(tacsat)

#Read in the phytoplankton data
path2phyto <- "C:/temp/"
phyto <- read.table(paste(path2phyto,"a34phy040616.txt",sep=""))

#Convert the class to matrix
phyto <- as.matrix(phyto)

#The data is organised in such a way that 'on land' cells get value -99, R prefers NAs
phyto[which(phyto == -99)][] <- NA

#The orientation is a bit off, so transpose the data and change mirror over latitude (normally you have to look at your data to see how its organised)
phyto <- t(phyto)[,dim(phyto)[1]:1]

#Make a little picture
image(phyto)
#You can see the contours of the UK and the Netherlands & Denmark and even the southern part of Norway in there. Right the area most of our VMS pings are situated as well.

#Although missing from the phyto file, we know what grid cell resolution is associated with this data.
dimnames(phyto) <- rev(list(lat=seq(48.3833,65.9833,1/10)+1/20,lon=seq(-4.1667,13.1667,1/6)[1:83]+1/12))

#The phyto file is currently a matrix, but it would be easier to handle if it would be a data.frame with longitude and latitude columns.
df <- expand.grid(SI_LONG=dimnames(phyto)[[1]],SI_LATI=dimnames(phyto)[[2]])
df$SI_LONG <- anf(df$SI_LONG); df$SI_LATI <- anf(df$SI_LATI)
df$PHYTO <- c(phyto)

#Let's only save those records with data
df <- subset(df,is.na(df$PHYTO)==F)
```

The data needs to get a time stamp too, because it only represents 2 weeks (and allows you to add more weeks of data below the current data in the same dataframe). In that way, you can link your VMS with e.g. a whole year of phytoplankton data at once.

```

#Adding at date-time stamp to the phytoplankton data
df$SI_DATIM <- as.POSIXct("25-06-1800 14:00",format="%d-%m-%Y %H:%M")

#Now link the phytoplankton data to the VMS pings
res <- clipObs2Tacsat(tacsat,df,method="grid",control.grid=list(resx=0.1,resy=0.05,gridBbox="obs"),temporalRange=c(-(7*24*60),(7*24*60)),all.t=F)
```

That was just linking the two datasets, however, we would like do some sort of analyses with it. Perhaps associate each VMS ping with a phytoplankton value! Keep well in mind however that we do not link phytoplankton to VMS but VMS to phytoplankton! So only those VMS records that are within the 2 weeks of our phytoplankton data, and appear at the right spot will be linked to our phytoplankton data. In statistics, a model will look like this: phytoplankton ~ VMS + .... and not VMS ~ phytoplankton!

```

head(res[[1]]) #The total observation dataset, now gridded with grid index value
head(res[[2]]) #All the linked VMS points, also with grid index value
tacsatLinked <- res[[2]]
tacsatLinked$PHYTO <- res[[1]]$PHYTO[match(res[[2]]$GR_ID,tacsatLinked$GR_ID)]

#A completely arbitrary picture of the results
# Do they fish harder when there is more phytoplankton?
plot(tacsatLinked$SI_SP~tacsatLinked$PHYTO,xlab="Phytoplankton abundance",ylab="Speed (knots)",pch=19)

#And which phytoplankton datapoints got linked up in the end:
plotTools(tacsatLinked,level="gridcell",xlim=c(-4,9),ylim=c(51,60),gridcell=c(0.1,0.05),control.tacsat=list(clm="PHYTO"),col=heat.colors(9))
```

### Exercise 1 ###
  1. There is an option to change from grid to a 'distance' based calculation in the 'clipObs2Tacsat' function. Perform the same analyses as above, but now with method="euclidean" and threshold = 10km.
  2. How many records are returned in the first analyses and how many in the second, can you explain the difference

  <details><summary>Show answer</summary>
  <p>

1. A lot of the exercise is already performed above and we only need to make a small modification. However, below I show the entire code workflow to arrive at the correct answer.

```

#Only use the VMS data in this instance
data(tacsat)
tacsat <- sortTacsat(tacsat)

#Read in the phytoplankton data
path2phyto <- "D:/"
phyto <- read.table(paste(path2phyto,"a34phy040616.txt",sep=""))


#Convert the class to matrix
phyto <- as.matrix(phyto)


#The data is organised in such a way that 'on land' cells get value -99, R prefers NAs
phyto[which(phyto == -99)][] <- NA


#The orientation is a bit off, so transpose the data and change mirror over latitude (normally you have to look at your data to see how its organised)
phyto <- t(phyto)[,dim(phyto)[1]:1]


#Make a little picture
image(phyto)
#You can see the contours of the UK and the Netherlands & Denmark and even the southern part of Norway in there. Right the area most of our VMS pings are situated as well.


#Although missing from the phyto file, we know what grid cell resolution is associated with this data.
dimnames(phyto) <- rev(list(lat=seq(48.3833,65.9833,1/10)+1/20,lon=seq(-4.1667,13.1667,1/6)[1:83]+1/12))


#The phyto file is currently a matrix, but it would be easier to handle if it would be a data.frame with longitude and latitude columns.
df <- expand.grid(SI_LONG=dimnames(phyto)[[1]],SI_LATI=dimnames(phyto)[[2]])
df$SI_LONG <- anf(df$SI_LONG); df$SI_LATI <- anf(df$SI_LATI)
df$PHYTO <- c(phyto)


#Let's only save those records with data
df <- subset(df,is.na(df$PHYTO)==F)

#Adding at date-time stamp to the phytoplankton data
df$SI_DATIM <- as.POSIXct("25-06-1800 14:00",format="%d-%m-%Y %H:%M")

#Now link the phytoplankton data to the VMS pings
original <- clipObs2Tacsat(tacsat,df,method="grid",control.grid=list(resx=0.1,resy=0.05,gridBbox="obs"),temporalRange=c(-(7*24*60),(7*24*60)),all.t=F)

new      <- clipObs2Tacsat(tacsat,df,method="euclidean",control.euclidean=list(threshold=10),temporalRange=c(-(7*24*60),(7*24*60)),all.t=F)

original1 <- original[[2]]
new1 <- new[[2]]

dim(original1)
dim(new1)

```

<p>

2) In the original code, 776 records were returned, in the new selection, 2978 records were returned.
The difference relates to the size of the gridcell specified in the original case. Under those conditions each gridcell measured approx 7 by 5.5 km. Which meant that VMS pings within that 7 by 5.5km cell were 'linked' to the phytoplankton data.
In the new situation you have selected a much larger area, which is 20km in diameter. And under those conditions, many more VMS
pings could be linked to the phytoplankton data.
    

  </p>
</details>