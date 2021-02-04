---
title: "Cities Utilities"
author: "Fred Ramos"
output: html_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = FALSE,message = FALSE,warning = FALSE)
library(sf)
library(ipumsr)
library(dbplyr)
library(tidyverse)
library(knitr)
library(ggplot2)
library(plyr)
library(leaflet)
library(mapview)
library(BAMMtools)
library(ggrepel)
library(reshape2)
library(cluster)
library(gridExtra)
library(grid)

getwd()
setwd("C:/Users/fredr/Dropbox/B_POSTDOC_UvA/City_Level_Database")

load("cities_merge_all.Rda")

```


```{r,include=FALSE}
########################correcting LAT/LONG for Johannesburg and Arusha

cities_merge_all <- cities_merge_all %>% mutate(LAT = replace(LAT, LAT == 6.842,-26.2040 ))
cities_merge_all <- cities_merge_all %>% mutate(LONG = replace(LONG, LONG == 3.634,28.0473 ))


cities_merge_all <- cities_merge_all %>% mutate(LAT = replace(LAT, LAT == 36.6953,-3.3699 ))
cities_merge_all <- cities_merge_all %>% mutate(LONG = replace(LONG, LONG == -3.3699,36.6953 ))

cities_merge_all <- cities_merge_all %>% mutate(LONG = replace(LONG, LONG == -39.045,-39.1 ))

########################################generating point simple feature 

cities_sf = st_as_sf(cities_merge_all, coords = c("LONG", "LAT"))

contients <- st_read("continent.shp")

conti <- sf::st_simplify(contients)

st_crs(contients)

st_crs(cities_sf)

st_crs(cities_sf) <- 4326 

cities_sf <- st_join(cities_sf, contients)

cities_merge_all <- as.data.frame(cities_sf)
cities_merge_all <- cities_merge_all %>% mutate(P_piped_w=100-P_No_piped_w)
```

### Sample of Cities

The sample includes 56 cities distributed around all the continents, with few cities in Europe and North America. The interactive map bellow shows the spatial distribution of the cities with simbols proportional to the city size.

```{r fig1, fig.width = 9}
leaflet() %>% addProviderTiles(providers$Esri.WorldGrayCanvas) %>% addCircles(data=cities_sf,popup = ~as.character(CITY), label = ~as.character(CITY),color = "darkred", radius = ~ (Urban_Ext))

```

The data set includes the measurement of urban extent depicted by satellite imagery in different periods around the years 1990, 2000 and 2015. The availability of census data in different periods varies across the sample and was organized in ways that is most close the period when the images are available. The observations were then aggregated in 3 time period: T1, T2 and T3. The scatter plot bellow shows the distribution of the year when the census data was collected and the year of the satellite imagery.  

```{r fig.align='center'}
cities_merge_all %>% ggplot() + 
  geom_point(aes(x=YEAR,y=year,shape=CONTINENT))+ labs(x = "Year of the Census Data", y = "Year of the Satellite Imagery")
```

The tables below present the descriptive statistic for the population size in different periods.

```{r}
cities_merge_all %>% filter(TIME == "T1") %>% group_by(CONTINENT) %>% 
  select(Urb_Ext_Pop) %>% 
  summarise_each(funs(n(),
                      Avrg_population=mean,
                      Min_population=min,
                      Max_population=max)) %>% 
                      data.frame() %>% ungroup() %>%  arrange(CONTINENT) %>% kable (caption = "TIME 1",digits=c(0,0,1))
```

```{r}
cities_merge_all %>% filter(TIME == "T2") %>% group_by(CONTINENT) %>% 
  select(Urb_Ext_Pop) %>% 
  summarise_each(funs(n(),
                      Avrg_population=mean,
                      Min_population=min,
                      Max_population=max)) %>% 
                      data.frame() %>% ungroup() %>%  arrange(CONTINENT) %>% kable (caption = "TIME 2",digits=c(0,0,1))
```

```{r}
cities_merge_all %>% filter(TIME == "T3") %>% group_by(CONTINENT) %>% 
  select(Urb_Ext_Pop) %>% 
  summarise_each(funs(n(),
                      Avrg_population=mean,
                      Min_population=min,
                      Max_population=max)) %>% 
                      data.frame() %>% ungroup() %>%  arrange(CONTINENT) %>% kable (caption = "TIME 3",digits=c(0,0,1))
```

### Populational density and fragmentation of the built up area

The density plot shows that cities diminished populational density over the three periods and increased the fragmentation of the built up area

```{r fig2, fig.width = 9}

means1 <- ddply(cities_merge_all, "TIME", summarise, grp.mean=mean(Fragmentation))


cities_merge_all %>% filter(!is.na(Urb_Ext_Pop)) %>%
  ggplot(aes(x=Fragmentation, color=TIME, fill=TIME)) +
  geom_density(alpha = 0.1) + geom_vline(data=means1, aes(xintercept = grp.mean, color=TIME),linetype="dashed")+theme_bw() ->p1


means2 <- ddply(cities_merge_all, "TIME", summarise, grp.mean=mean(Urb_Ext_Dens))


cities_merge_all %>% filter(!is.na(Urb_Ext_Pop)) %>%
  ggplot(aes(x=Urb_Ext_Dens, color=TIME, fill=TIME)) +
  geom_density(alpha = 0.1) + geom_vline(data=means2, aes(xintercept = grp.mean, color=TIME),linetype="dashed")+theme_bw() ->p2

grid.arrange(p2, p1, ncol = 2)
```




### Access to water

Analyzing the evolution of the access to piped water is possible to observe a diversity of situations across the cities. Cities in Latin America managed to consistently increase the provision of piped water over the period. In the same period, some cities couldn`t manage to guarantee the access. 

```{r fig3, fig.height = 10, fig.width = 12}

cities_merge_all %>% filter(!is.na(P_piped_w)) %>%
  ggplot(aes(x=TIME, y=P_piped_w, group=CITY)) +
  facet_wrap(~CITY) +
  geom_line()+
  geom_point()+ ggrepel::geom_text_repel(aes(label = YEAR), size=3)+labs(title = "Percentage of households witht access to piped water") +
  theme_bw()
```

The general evolution by continent shows that some cities in Asia and Africa had worsened the access over the three periods. 

```{r}
cities_merge_all %>% filter(!is.na(P_piped_w)) %>%
  ggplot(aes(x=P_piped_w, y=CONTINENT))+ 
  facet_wrap(~TIME) +
  geom_point() + labs(title = "Percentage Household with piped water") +
  xlab("Percentage Household with Piped Water") + ylab("Continent")+
  theme_bw()
```

 The evolution of the population of the city and the access to piped water follows specific patterns by city. In general, the most populous cities managed to increase the access for piped water being Manila the remarkable exception of this group.  
 
```{r fig4, fig.height = 8, fig.width = 10}
cities_merge_all %>% filter(!is.na(P_piped_w)) %>%
  ggplot(aes(x=P_piped_w, y=log(Urb_Ext_Pop),shape=CONTINENT,color=CONTINENT))+ 
  facet_wrap(~TIME) +
  geom_point() + ggrepel::geom_text_repel(aes(label = CITY), size=3)+labs(title = "Urban Population and Percentage Household without piped water")+
  xlab("Percentage Household with Piped Water") + ylab("Total population in the Urbinzed Area(log)")+
  theme_bw()
```

For some cities, the census data provides more detailed information about the type of water provision differentiating those that have access to piped water inside of the household form those that have access only outside as a collective infrastructure.  The graph below presents the distribution of the type of water provision for the cities where the information is available.

{r fig5, fig.height = 10, fig.width = 14}
cities_water_detail <- cities_merge_all %>% filter(!is.na(Piped_outside_w)) 

#calculating total

cities_water_detail$total_Wdetail <- rowSums(cities_water_detail[,c("Yes_piped_w","Piped_inside_w","Piped_exclusive_w","Piped_shared_w","Piped_outside_w","Piped_outside_in_build_w","Piped_within_build_w","Piped_outside_plot_w","Acces_public_water_w","No_piped_w","Unknown_w")],na.rm=TRUE)

#calculating percentages of relevant variables

cities_water_detail$P_piped_inside_w <- (cities_water_detail$Piped_inside_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_piped_exclusive_w <- (cities_water_detail$Piped_exclusive_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Piped_shared_w <- (cities_water_detail$Piped_shared_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Piped_outside_w <- (cities_water_detail$Piped_outside_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Piped_outside_in_build_w <- (cities_water_detail$Piped_outside_in_build_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Piped_within_build_w <- (cities_water_detail$Piped_within_build_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Piped_outside_plot_w <- (cities_water_detail$Piped_outside_plot_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Acces_public_water_w <- (cities_water_detail$Acces_public_water_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_No_piped_w <- (cities_water_detail$No_piped_w/cities_water_detail$total_Wdetail)*100
cities_water_detail$P_Unknown_w <- (cities_water_detail$Unknown_w/cities_water_detail$total_Wdetail)*100


#donut graph for city
cities_water_detail <- cities_water_detail[,-c(3:123)]

cities_water_detail$total_W <- rowSums(cities_water_detail[,c("P_No_piped_w" ,"P_piped_inside_w","P_Piped_outside_w","P_Unknown_w")],na.rm=TRUE)
cities_water_detail$P_NIU <- (100 -  cities_water_detail$total_W)

cities_water_detail <- cities_water_detail %>% subset(select = -c(CONTINENT,geometry,P_piped_w,total_Wdetail,P_piped_exclusive_w,P_Piped_shared_w,P_Piped_outside_in_build_w,P_Piped_within_build_w,P_Piped_outside_plot_w,P_Acces_public_water_w,total_W) )


cities_water_detail_gth <- gather(cities_water_detail, variable,value, -CITY,-TIME)


cities_water_detail_gth %>% ggplot(aes(x = TIME, y = value, fill = variable)) +
  geom_col(position = position_dodge())+ facet_wrap(~CITY)+
  scale_fill_manual(values = c("gray45", "tomato4", "slateblue", "orange2", "black"),name = "% by water infrastructure", breaks = c("P_piped_inside_w","P_Piped_outside_w","P_No_piped_w","P_Unknown_w","P_NIU"), labels=c("Piped Inside","Piped Outside","Not Piped","Unkown","Not in the Universe"))+
  theme_bw()

```

### Access to solid waste disposal collection 

For some cities, the dataset contains information about the evolution of the solid waste disposal collected by a sanitation service. In general, there has been an improvement in the access for this service with important differences among the sample. 

```{r fig6, fig.height = 10, fig.width = 10}
cities_merge_all$P_Collected_tr <- (cities_merge_all$Collected_all_tr/cities_merge_all$Total_all_tr)*100


cities_merge_all %>% filter(!is.na(P_Collected_tr)) %>%
  ggplot(aes(x=TIME, y=P_Collected_tr, group=CITY)) +
  facet_wrap(~CITY) +
  geom_line()+
  geom_point()+ ggrepel::geom_text_repel(aes(label = YEAR), size=3)+labs(title = "Percentage of households with solid waste disposal collected by a sanitation service") +
  theme_bw()
```

The general evolution by continent shows positive trends over the three periods. Nevertheless, the pace of the improvements has been different according the continent.

```{r}
cities_merge_all %>% filter(!is.na(P_Collected_tr)) %>%
  ggplot(aes(x=P_Collected_tr, y=CONTINENT))+ 
  facet_wrap(~TIME) +
  geom_point() + labs(title = "Percentage Household with access to solid waste disposal collection") +
  xlab("Percentage Household with solid waste disposal collected by a sanitation service") + ylab("Continent")+
  theme_bw()
```

For some cities, is possible to have a detailed description of the type of destination

r}

cities_trash_detail <- cities_merge_all[,-c(3:76)]

cities_trash_detail <- cities_trash_detail[,-c(35:50)]

cities_trash_detail <- cities_trash_detail[,-c(37)]

accra_trah_deatil <- cities_trash_detail %>% filter(CITY=="accra")

accra_trah_deatil <- accra_trah_deatil %>% filter(TIME=="T3")
  
onlyNAcolumns_idx  <- colSums( !is.na(accra_trah_deatil) ) == 0

accra_trah_deatil_a <- accra_trah_deatil[,!onlyNAcolumns_idx]

accra_trah_deatil_a<- dplyr::select_if(accra_trah_deatil_a, is.numeric)

accra_trah_deatil_a <- accra_trah_deatil_a[,-c(9:13)]

accra_trah_deatil_a<- as.matrix(accra_trah_deatil_a)

par(las=2)
par(mar=c(5,8,4,2))
barplot(accra_trah_deatil_a,main="Trash Destination in Accra (2010)", horiz=TRUE, names.arg=c("Not_in_universe", "Collected in house", "Collect by Container","Burned","Buried","Communal Dump","Other Dump","Other"), cex.names=0.8)
```

{r}
addis_trah_deatil <- cities_trash_detail %>% filter(CITY=="addis ababa")

addis_trah_deatil <- addis_trah_deatil %>% filter(TIME=="T3")

onlyNAcolumns_idx  <- colSums( !is.na(addis_trah_deatil) ) == 0

addis_trah_deatil <- addis_trah_deatil[,!onlyNAcolumns_idx]

addis_trah_deatil<- dplyr::select_if(addis_trah_deatil, is.numeric)

addis_trah_deatil <- addis_trah_deatil[,-c(8:12)]

addis_trah_deatil<- as.matrix(addis_trah_deatil)

par(las=2)
par(mar=c(5,8,4,2))
barplot(addis_trah_deatil,main="Trash Destination in Addis Ababa (2007)", horiz=TRUE, names.arg=c("Not_in_universe", "Collected in house", "Collect by Container","Burned or Buried","Streets or Vacant Land","River or Lake","Other"), cex.names=0.8)
```

### Access to adequate sewage disposal 

The infrastructure to collection and destination of liquid waste varies among the sample. With few exceptions, is possible to observe that during the last three decades cities managed to expand the infrastructure to adequate sewage destination. It is important to highlight that the category for ‘adequate sewage destination’ includes households connected to sewage system or septic tank. 


{r fig10, fig.height = 10, fig.width = 10}
cities_merge_all %>% filter(P_adequated_sw>0) %>%
  ggplot(aes(x=TIME, y=P_adequated_sw, group=CITY)) +
  facet_wrap(~CITY) +
  geom_line()+
  geom_point()+ ggrepel::geom_text_repel(aes(label = YEAR), size=3)+labs(title = "Percentage of households with adequate sewage destination") +
  theme_bw()
```


{r}
cities_merge_all %>% filter(P_adequated_sw>0) %>%
  ggplot(aes(x=P_adequated_sw, y=CONTINENT))+ 
  facet_wrap(~TIME) +
  geom_point() + labs(title = "Percentage of households with adequate sewage destination") +
  xlab("Percentage of households with adequate sewage destination") + ylab("Continent")+
  theme_bw()
```


{r fig12, fig.height = 10, fig.width = 14}
colnames(cities_merge_all)[68] <- "SEWAGE_public_disposal"

sewage_detail<- cities_merge_all %>% filter(!is.na(SEWAGE_public_disposal))

sewage_detail <- sewage_detail [,c(1:2,68:71)]

sewage_detail$total_sw <- rowSums(sewage_detail[,c(3,4,5,6)],na.rm=TRUE)

sewage_detail$P_SEWAGE_public_disposal <- (sewage_detail$SEWAGE_public_disposal/sewage_detail$total_sw)*100
sewage_detail$P_Septic_tank <- (sewage_detail$`Septic tank (private sewage disposal)` /sewage_detail$total_sw)*100
sewage_detail$P_Not_connected <- (sewage_detail$`Not connected to sewage disposal system` /sewage_detail$total_sw)*100
sewage_detail$P_Unknown <- (sewage_detail$Unknown_sw /sewage_detail$total_sw)*100

sewage_detail <- sewage_detail [,-c(3:7)]

cities_sewage_detail_gth <- gather(sewage_detail, variable,value, -CITY,-TIME)

cities_sewage_detail_gth %>% ggplot(aes(x = TIME, y = value, fill = variable))+
  geom_col(position = position_dodge()) + facet_wrap(~CITY) + labs(title = "Percentage of Househols by Sewage Disposal") +
  scale_fill_manual(values = c("gray45", "tomato4", "slateblue", "orange2"),name="% Households by Sewage Destination", breaks = c("P_SEWAGE_public_disposal","P_Septic_tank","P_Not_connected","P_Unknown"), labels=c("Public Sewage Network","Septic Tank","Not connected","Unkown"))+
  theme_bw()
```




