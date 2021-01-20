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



