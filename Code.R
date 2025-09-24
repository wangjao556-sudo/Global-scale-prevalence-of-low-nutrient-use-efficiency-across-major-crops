##load package
```{r}

library(readxl)
library(writexl)
library(data.table)
library(dplyr)
library(tidyr)
library(tidyverse)
library(purrr)
library(reshape2)


library(psych)
library(caret)
library(randomForest)
library(rfPermute)
library(parallel)
library(foreach)
library(doParallel)
library(EnvStats)
library(ggsignif)


library(ggplot2)
library(plotly)
library(patchwork)
library(gridExtra)
library(ggExtra)


library(RColorBrewer)
library(ggsci)
library(ggthemes)
library(viridis)
library(hrbrthemes)


library(ggpmisc)
library(ggpubr)
library(ggstatsplot)
library(ggpie)
library(VennDiagram)
library(eulerr)
library(corrplot)
library(plotbiomes)
library(rasterVis)


library(sp)
library(raster)
library(rgdal)
library(sf)
library(terra)


library(webshot)
```
##sample point
```{r}


grid <- expand.grid(lon = seq(-180, 180, length.out = 4320), lat = seq(-90, 90, length.out = 2160))
points_data <- SpatialPointsDataFrame(
  coords = grid,
  data = data.frame(ID = paste0("Point_", 1:nrow(grid))),
  proj4string = CRS("+proj=longlat +datum=WGS84")
)

raster_data<-raster("RICE.tif")
plot(raster_data)
extracted_values <- extract(raster_data, points_data)
na_index <- is.na(extracted_values)
na_count <- sum(is.na(extracted_values)) 
print(na_count)

points_data$rice  <- extracted_values


raster_data<-raster("wheat.tif")
plot(raster_data)
extracted_values <- extract(raster_data, points_data)
na_index <- is.na(extracted_values)
na_count <- sum(is.na(extracted_values)) 
print(na_count)

points_data$wheat  <- extracted_values

raster_data<-raster("maize.tif")
plot(raster_data)
extracted_values <- extract(raster_data, points_data)
na_index <- is.na(extracted_values)
na_count <- sum(is.na(extracted_values)) 
print(na_count)

points_data$maize  <- extracted_values


raster_data<-raster("soybean.tif")
plot(raster_data)
extracted_values <- extract(raster_data, points_data)
na_index <- is.na(extracted_values)
na_count <- sum(is.na(extracted_values)) 
print(na_count)
points_data$soybean  <- extracted_values

points_df <- as.data.frame(points_data)



points_df$row_number <- seq_len(nrow(points_df))
biaorice<- points_df[!is.na(points_df$rice), ]
biaowheat<- points_df[!is.na(points_df$wheat), ]
biaomaize<- points_df[!is.na(points_df$maize), ]
biaosoybean<- points_df[!is.na(points_df$soybean), ]

biaorice$rice <- biaorice$row_number
biaowheat$wheat <- biaowheat$row_number
biaomaize$maize <- biaomaize$row_number
biaosoybean$soybean <- biaosoybean$row_number



venn_plot <- venn.diagram(
  x = list(biaorice$rice, biaowheat$wheat, biaomaize$maize, biaosoybean$soybean),
  scaled = TRUE,
  fontface = "bold",
  category.names = c("Rice", "Wheat", "Maize", "Soybean"),
  fill=c('#FF6F00FF','#C71000FF','#008EA0FF','#8A4198FF'),
  alpha= 0.2,
  output = TRUE,
  cat.cex = 2, 
  cat.fontface = "bold",  
  cat.col=c('#FF6F00FF','#C71000FF','#008EA0FF','#8A4198FF'),   
  cat.default.pos = "text",  
  output=TRUE,
  filename='韦恩图.png',
  imagetype="png",  
  resolution = 600,  
  compression = "lzw"
  
)

grid.draw(venn_plot)


a<-list(Rice=biaorice$rice,Wheat=biaowheat$wheat, Maize=biaomaize$maize, Soybean=biaosoybean$soybean)
plot(euler(a),fills= list(fill=c('#FF6F00FF','#C71000FF','#008EA0FF','#8A4198FF'),alpha=0.2))




biao1<-read_excel("相关性全.xlsx")
colnames(biao1)
biao1$NUE[biao1$NUE == 0] <- NA
biao1$PUE[biao1$PUE == 0] <- NA
biao1 <- biao1[!(is.na(biao1$NUE) & is.na(biao1$PUE)), ]

MI<-biao1 
print(unique(MI$Croptype))
head(MI)
MI <- MI[!(MI$Croptype %in% c("Rotation", "Other")), ]

count_non_na <- biao1 %>%
  summarise(N = sum(!is.na(NUE)))
count_non_na <- biao1 %>%
  summarise(N = sum(!is.na(PUE)))



MI$Croptype <- factor(MI$Croptype, levels = c("Rice","Wheat","Maize", "Soybean"))
mean_values <- MI %>%
  group_by(Croptype) %>%
  summarise(
    N_N = sum(!is.na(NUE)),
    mean_N = mean(NUE, na.rm = TRUE),
    median_N = median(NUE, na.rm = TRUE),
    sd_N = sd(NUE, na.rm = TRUE),
    N_P = sum(!is.na(PUE)),
    mean_P = mean(PUE, na.rm = TRUE),
    median_P = median(PUE, na.rm = TRUE),
    sd_P = sd(PUE, na.rm = TRUE)
  )
mean_values



my_colors <- c( "#FF6F00FF","#C71000FF","#008EA0FF","#8A4198FF") 
P4=ggplot(data=MI, aes(x=NUE, group=Croptype, fill=Croptype)) +
  geom_density(adjust=6, alpha=0.38) +
  theme_bw()+ scale_fill_manual(values = my_colors) + theme(legend.text = element_text(size = 18), 
                                                            
                                                            legend.position = "none",legend.title = element_text(size = 19))+
  theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  ylab("Density")+
  xlab("NUE (%)")+
  theme(axis.text.y = element_text(color="black",size=26),axis.text.x = element_text(color="black",size=26),
        axis.title.y = element_text(size=26),axis.title.x = element_text(size=26),
        plot.margin = unit(c(0.5, 0.5, 0.2, 0), "cm")  
  )+
  geom_vline(xintercept = 45.55, color="#FF6F00FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 49.59, color="#C71000FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 44.96, color="#008EA0FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 68.55, color="#8A4198FF", linetype="dashed",size=1)+
  xlim(0, 200)+
  scale_y_continuous(limits = c(0, 0.012), expand = c(0.02, 0),breaks = c(0,0.004, 0.008, 0.012),labels = c(0.000,0.004, 0.008, 0.012) ) +  
  
  theme(axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    plot.background = element_rect(fill = "transparent",colour = NA))
P4


ggsave(
  filename = "NUE_M.pdf",  
  plot = P4, 
  width = 7,             
  height = 6,            
  units = "in",           
  bg = "transparent",     
  device = "pdf",         
)


setwd("1.22数据补充完图1重新画")



MI <- MI[!(MI$Croptype == "Maize" & MI$PUE > 100), ]
MI$Croptype <- factor(MI$Croptype, levels = c("Rice","Wheat","Maize", "Soybean"))
MI$PUE[MI$Croptype == "Maize" & MI$PUE > 100] <- NA
mean_values <- ddply(MI,c("Croptype"),
                     summarise,N=sum(!is.na(PUE)),mean=mean(PUE ,na.rm=TRUE),median=median(PUE ,na.rm=TRUE), sd=sd(PUE,na.rm=TRUE))
mean_values


my_colors <- c( "#FF6F00FF","#C71000FF","#008EA0FF","#8A4198FF") 
P4=ggplot(data=MI, aes(x=PUE, group=Croptype, fill=Croptype)) +
  geom_density(adjust=6, alpha=0.38) +
  theme_bw()+ scale_fill_manual(values = my_colors) + theme(legend.text = element_text(size = 18), 
                                                            
                                                            legend.position = "none",legend.title = element_text(size = 19))+
  theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  ylab("Density")+
  xlab("PUE (%)")+
  theme(axis.text.y = element_text(color="black",size=26),axis.text.x = element_text(color="black",size=26),
        axis.title.y = element_text(size=26),axis.title.x = element_text(size=26),
        plot.margin = unit(c(0.5, 0.5, 0.2, 0), "cm")  
  )+
  geom_vline(xintercept = 37.99, color="#FF6F00FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 18.15, color="#C71000FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 24.38, color="#008EA0FF", linetype="dashed",size=1)+
  geom_vline(xintercept = 14.6, color="#8A4198FF", linetype="dashed",size=1)+
  xlim(0, 150)+
  scale_y_continuous(limits = c(0, 0.024), expand = c(0.02, 0),breaks = c(0,0.008, 0.016, 0.024),labels = c(0,0.008, 0.016, 0.024) ) +  
  theme(axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    plot.background = element_rect(fill = "transparent",colour = NA))
P4


ggsave(
  filename = "PUE_M.pdf",  
  plot = P4, 
  width = 7,             
  height = 6,            
  units = "in",           
  bg = "transparent",     
  device = "pdf",         
)

palette <- c(brewer.pal(11, "RdYlBu")[1:5], brewer.pal(11, "RdYlBu")[7:11])
pdf("密度图.pdf", width = 6, height = 5)
ggplot(data = biao1, mapping = aes(x = MAT, y = MAP/10)) +
  geom_hex(bins = 20, color=c("#D7DADB"), aes(fill = ..count..))+
  theme_classic()+
  scale_fill_gradientn(colours = rev(palette),
                       limits = c(0, 150),  
                       breaks = c(1, 50, 100, 150),
                       labels = c(1, 50, 100, 150))+
  guides(fill = guide_colourbar(barwidth = 1,
                                barheight = 16))+
  theme_bw()+
  ylab(expression("MAP (cm)")) +   
  xlab(expression("MAT (°C)")) +
  theme(
    axis.text = element_text(size = 20),                
    axis.title = element_text(size = 20),               
    legend.title = element_text(size = 20),             
    legend.text = element_text(size = 20),              
    panel.border = element_rect(fill = NA, color = "black", size = 1.5, linetype = "solid"),
    axis.ticks = element_line(size = 0.8, color = "black"),
    axis.ticks.length = unit(0.2, "cm") )
dev.off()




```
###Time Trend
```{r}
############# Fig. 2a################
Nrate<- read.xlsx("Source Data Fig. 2.xlsx",sheet="Fig. 2a")

fitMaize <- lm(Maize ~ Year, data=Nrate)
segmented.fitMaize <- segmented(fitMaize, seg.Z = ~Year, npsi=1)
summary(segmented.fitMaize)
plot(segmented.fitMaize, col='#F39B7FFF', lwd= 2.5)
points(Maize ~ Year, data=Nrate)
intercept(segmented.fitMaize)
slope(segmented.fitMaize)

fitRice <- lm(Rice ~ Year, data=Nrate)
segmented.fitRice <- segmented(fitRice, seg.Z = ~Year, npsi=1)
summary(segmented.fitRice)
plot(segmented.fitRice, col='#F39B7FFF', lwd= 2.5)
points(Rice ~ Year, data=Nrate)
intercept(segmented.fitRice)
slope(segmented.fitRice)

fitSoybean <- lm(Soybean ~ Year, data=Nrate)
segmented.fitSoybean <- segmented(fitSoybean, seg.Z = ~Year, npsi=1)
summary(segmented.fitSoybean)
plot(segmented.fitSoybean, col='#F39B7FFF', lwd= 2.5)
points(Soybean ~ Year, data=Nrate)
intercept(segmented.fitSoybean)
slope(segmented.fitSoybean)

fitWheat <- lm(Wheat ~ Year, data=Nrate)
segmented.fitWheat <- segmented(fitWheat, seg.Z = ~Year, npsi=1)
summary(segmented.fitWheat)
plot(segmented.fitWheat, col='#F39B7FFF', lwd= 2.5)
points(Wheat ~ Year, data=Nrate)
intercept(segmented.fitWheat)
slope(segmented.fitWheat)

fitAll <- lm(All ~ Year, data=Nrate)
segmented.fitAll <- segmented(fitAll, seg.Z = ~Year, npsi=1)
summary(segmented.fitAll)
plot(segmented.fitAll, col='#F39B7FFF', lwd= 2.5)
points(All ~ Year, data=Nrate)
intercept(segmented.fitAll)
slope(segmented.fitAll)

NrateM <- Nrate %>%
  mutate(Color = case_when(
    Year < 1981 | Year == 1981 ~ "A",
    Year > 1981 & Year < 2018.1 ~ "B"
  ))
NrateR <- Nrate %>%
  mutate(Color = case_when(
    Year < 1984 | Year == 1984 ~ "A",
    Year > 1984 & Year < 2018.1 ~ "B"
  ))
NrateS <- Nrate %>%
  mutate(Color = case_when(
    Year < 1998 | Year == 1998 ~ "A",
    Year > 1998 & Year < 2018.1 ~ "B"
  ))
NrateW <- Nrate %>%
  mutate(Color = case_when(
    Year < 1985 | Year == 1985 ~ "A",
    Year > 1985 & Year < 2018.1 ~ "B"
  ))
NrateA <- Nrate %>%
  mutate(Color = case_when(
    Year < 1985 | Year == 1985 ~ "A",
    Year > 1985 & Year < 2018.1 ~ "B"
  ))

N1 <- ggplot()+
  geom_point(data=Nrate,aes(x = Year, y = Maize),shape=1,stroke=1.5,size =5,color = "#008EA0FF") +
  geom_point(data=Nrate,aes(x = Year, y = Rice),shape=1,stroke=1.5,size = 5,color = "#FF6F00FF") +
  geom_point(data=Nrate,aes(x = Year, y = Soybean),shape=1,stroke=1.5,size = 5,color = "#8A4198FF") +
  geom_point(data=Nrate,aes(x = Year, y = Wheat),shape=1,stroke=1.5,size = 5,color = "#C71000FF") +
  geom_point(data=Nrate,aes(x = Year, y = All),shape=1,stroke=1.5,size =5,color = "#FF95A8FF") +
  geom_smooth(data = NrateM, mapping = aes(x = Year, y =Maize), 
              method = "gam", 
              formula = y ~ x + I((x >= 1981 ) * (x - 1981)),
              color = "#008EA0FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NrateR, mapping = aes(x = Year, y =Rice), 
              method = "gam", 
              formula = y ~ x + I((x >= 1984 ) * (x - 1984)),
              color = "#FF6F00FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NrateS, mapping = aes(x = Year, y =Soybean), 
              method = "gam", 
              formula = y ~ x + I((x >= 1998 ) * (x - 1998)),
              color = "#8A4198FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NrateW, mapping = aes(x = Year, y =Wheat), 
              method = "gam", 
              formula = y ~ x + I((x >= 1985 ) * (x - 1985)),
              color = "#C71000FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NrateA, mapping = aes(x = Year, y =All), 
              method = "gam", 
              formula = y ~ x + I((x >= 1985 ) * (x - 1985)),
              color = "#FF95A8FF", linewidth = 1.2,linetype="solid") +
  xlab("Year")+
  ylab(expression("Input N (kg ha"^{-1}*")"))+
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  theme(legend.position = c(0.5, 0.6), legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1985, linetype = "dashed", color =  "black",size=0.8)+
  geom_rect(aes(xmin=1984,xmax=1986,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1984, linetype = "dashed", color =  "#FF6F00FF",size=0.8)+
  geom_rect(aes(xmin=1982,xmax=1986,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1998, linetype = "dashed", color =   "#8A4198FF",size=0.8)+
  geom_rect(aes(xmin=1997,xmax=1999,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1981, linetype = "dashed", color =  "#008EA0FF",size=0.8)+
  geom_rect(aes(xmin=1978,xmax=1984,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  coord_cartesian(xlim = c(1960, 2020),ylim = c(-18, 100)) +
  scale_y_continuous(breaks = c(0,25,50,75,100))
N1

Nrate1<-read_excel("Source Data Fig. 2.xlsx",sheet="Fig. 2a")
N2 <- vt_export_json(vt_input_from_df(Nrate1, hierachyVar0 = "Total",
                                      hierachyVar1="Country",hierachyVar2 = "Country",
                                      colorVar = "color", weightVar="portion",
                                      labelVar = "Country"),
                     
)
N2 <- vt_d3(N2,seed=180)
N2

################## Fig. 2b #####################
Prate<- read.xlsx("Souce Data Fig. 2.xlsx",sheet="Fig. 2b")

fitMaize <- lm(Maize ~ Year, data=Prate)
segmented.fitMaize <- segmented(fitMaize, seg.Z = ~Year, npsi=1)
summary(segmented.fitMaize)
plot(segmented.fitMaize, col='#F39B7FFF', lwd= 2.5)
points(Maize ~ Year, data=Prate)
intercept(segmented.fitMaize)
slope(segmented.fitMaize)

fitRice <- lm(Rice ~ Year, data=Prate)
segmented.fitRice <- segmented(fitRice, seg.Z = ~Year, npsi=1)
summary(segmented.fitRice)
plot(segmented.fitRice, col='#F39B7FFF', lwd= 2.5)
points(Rice ~ Year, data=Prate)
intercept(segmented.fitRice)
slope(segmented.fitRice)

fitSoybean <- lm(Soybean ~ Year, data=Prate)
segmented.fitSoybean <- segmented(fitSoybean, seg.Z = ~Year, npsi=1)
summary(segmented.fitSoybean)
plot(segmented.fitSoybean, col='#F39B7FFF', lwd= 2.5)
points(Soybean ~ Year, data=Prate)
intercept(segmented.fitSoybean)
slope(segmented.fitSoybean)

fitWheat <- lm(Wheat ~ Year, data=Prate)
segmented.fitWheat <- segmented(fitWheat, seg.Z = ~Year, npsi=1)
summary(segmented.fitWheat)
plot(segmented.fitWheat, col='#F39B7FFF', lwd= 2.5)
points(Wheat ~ Year, data=Prate)
intercept(segmented.fitWheat)
slope(segmented.fitWheat)

fitAll <- lm(All ~ Year, data=Prate)
segmented.fitAll <- segmented(fitAll, seg.Z = ~Year, npsi=1)
summary(segmented.fitAll)
plot(segmented.fitAll, col='#F39B7FFF', lwd= 2.5)
points(All ~ Year, data=Prate)
intercept(segmented.fitAll)
slope(segmented.fitAll)

PrateM <- Prate %>%
  mutate(Color = case_when(
    Year < 1981 | Year == 1981 ~ "A",
    Year > 1981 & Year < 2018.1 ~ "B"
  ))
PrateR <- Prate %>%
  mutate(Color = case_when(
    Year < 1972 | Year == 1972 ~ "A",
    Year > 1972 & Year < 2018.1 ~ "B"
  ))
PrateS <- Prate %>%
  mutate(Color = case_when(
    Year < 1977 | Year == 1977 ~ "A",
    Year > 1977 & Year < 2018.1 ~ "B"
  ))
PrateW <- Prate %>%
  mutate(Color = case_when(
    Year < 1981 | Year == 1981 ~ "A",
    Year > 1981 & Year < 2018.1 ~ "B"
  ))
PrateA <- Prate %>%
  mutate(Color = case_when(
    Year < 1979 | Year == 1979 ~ "A",
    Year > 1979 & Year < 2018.1 ~ "B"
  ))

P1 <- ggplot()+
  geom_point(data=Prate,aes(x = Year, y = Maize),shape=1,stroke=1.5,size =5,color = "#008EA0FF") +
  geom_point(data=Prate,aes(x = Year, y = Rice),shape=1,stroke=1.5,size = 5,color = "#FF6F00FF") +
  geom_point(data=Prate,aes(x = Year, y = Soybean),shape=1,stroke=1.5,size = 5,color = "#8A4198FF") +
  geom_point(data=Prate,aes(x = Year, y = Wheat),shape=1,stroke=1.5,size = 5,color = "#C71000FF") +
  geom_point(data=Prate,aes(x = Year, y = All),shape=1,stroke=1.5,size =5,color = "#FF95A8FF") +
  geom_smooth(data = PrateM, mapping = aes(x = Year, y =Maize), 
              method = "gam", 
              formula = y ~ x + I((x >= 1981 ) * (x - 1981)),
              color = "#008EA0FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PrateR, mapping = aes(x = Year, y =Rice), 
              method = "gam", 
              formula = y ~ x + I((x >= 1972 ) * (x - 1972)),
              color = "#FF6F00FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PrateS, mapping = aes(x = Year, y =Soybean), 
              method = "gam", 
              formula = y ~ x + I((x >= 1977 ) * (x - 1977)),
              color = "#8A4198FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PrateW, mapping = aes(x = Year, y =Wheat), 
              method = "gam", 
              formula = y ~ x + I((x >= 1981 ) * (x - 1981)),
              color = "#C71000FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PrateA, mapping = aes(x = Year, y =All), 
              method = "gam", 
              formula = y ~ x + I((x >= 1979 ) * (x - 1979)),
              color = "#FF95A8FF", linewidth = 1.2,linetype="solid") +
  xlab("Year")+
  ylab(expression("Input P (kg ha"^{-1}*")"))+
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  theme(legend.position = c(0.5, 0.6), legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1981, linetype = "dashed", color =  "black",size=0.8)+
  geom_rect(aes(xmin=1980,xmax=1982,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1972, linetype = "dashed", color =  "#FF6F00FF",size=0.8)+
  geom_rect(aes(xmin=1968,xmax=1976,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1977, linetype = "dashed", color =   "#8A4198FF",size=0.8)+
  geom_rect(aes(xmin=1974,xmax=1980,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1979, linetype = "dashed", color =  "#FF95A8FF",size=0.8)+
  geom_rect(aes(xmin=1977,xmax=1981,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  coord_cartesian(xlim = c(1960, 2020),ylim = c(-3,18)) +
  scale_y_continuous(breaks = c(0,5,10,15))
P1

Prate1<-read_excel("Source Data Fig. 2.xlsx",sheet="Fig. 2b")
P2 <- vt_export_json(vt_input_from_df(Prate1, hierachyVar0 = "Total",
                                      hierachyVar1="Country",hierachyVar2 = "Country",
                                      colorVar = "color", weightVar="portion",
                                      labelVar = "Country"),
                     
)
P2<-vt_d3(P2,seed=180)
P2

############### Fig. 2c ###############
NCrop <- read.xlsx("Souce Data Fig. 2.xlsx",sheet="Fig. 2c")
Ncrop <- NCrop[NCrop$Group == "NUE", ]
fitMaize <- lm(Maize ~ Year, data=NCrop)
segmented.fitMaize <- segmented(fitMaize, seg.Z = ~Year, npsi=1)
summary(segmented.fitMaize)
plot(segmented.fitMaize, col='#F39B7FFF', lwd= 2.5)
points(Maize ~ Year, data=NCrop)
intercept(segmented.fitMaize)
slope(segmented.fitMaize)

fitMaize <- lm(Maize ~ Year, data = NCrop)
segmented.fitMaize <- segmented(fitMaize, seg.Z = ~Year, npsi = 1)
predicted_values <- predict(segmented.fitMaize)
residuals <- residuals(segmented.fitMaize)
correction_factor <- 1  
NCrop$Maize_corrected <- NCrop$Maize - (correction_factor * residuals) 


fit_corrected <- lm(Maize_corrected ~ Year, data = NCrop)
summary(fit_corrected)
segmented_corrected <- segmented(fit_corrected, seg.Z = ~Year, npsi = 1)
summary(segmented_corrected)


fitRice <- lm(Rice ~ Year, data=NCrop)
segmented.fitRice <- segmented(fitRice, seg.Z = ~Year, npsi=1)
summary(segmented.fitRice)
plot(segmented.fitRice, col='#F39B7FFF', lwd= 2.5)
points(Rice ~ Year, data=NCrop)
intercept(segmented.fitRice)
slope(segmented.fitRice)

fitSoybean <- lm(Soybean ~ Year, data=NCrop)
segmented.fitSoybean <- segmented(fitSoybean, seg.Z = ~Year, npsi=1)
summary(segmented.fitSoybean)
plot(segmented.fitSoybean, col='#F39B7FFF', lwd= 2.5)
points(Soybean ~ Year, data=NCrop)
intercept(segmented.fitSoybean)
slope(segmented.fitSoybean)

fitWheat <- lm(Wheat ~ Year, data=NCrop)
segmented.fitWheat <- segmented(fitWheat, seg.Z = ~Year, npsi=1)
summary(segmented.fitWheat)
plot(segmented.fitWheat, col='#F39B7FFF', lwd= 2.5)
points(Wheat ~ Year, data=NCrop)
intercept(segmented.fitWheat)
slope(segmented.fitWheat)

fitAll <- lm(All ~ Year, data=NCrop)
segmented.fitAll <- segmented(fitAll, seg.Z = ~Year, npsi=1)
summary(segmented.fitAll)
plot(segmented.fitAll, col='#F39B7FFF', lwd= 2.5)
points(All ~ Year, data=NCrop)
intercept(segmented.fitAll)
slope(segmented.fitAll)
###################################
NCropM <- NCrop %>%
  mutate(Color = case_when(
    Year < 1969 | Year == 1969 ~ "A",
    Year > 1969 & Year < 2018.1 ~ "B"
  ))
NCropR <- NCrop %>%
  mutate(Color = case_when(
    Year < 1971 | Year == 1971 ~ "A",
    Year > 1971 & Year < 2018.1 ~ "B"
  ))
NCropS <- NCrop %>%
  mutate(Color = case_when(
    Year < 1977 | Year == 1977 ~ "A",
    Year > 1977 & Year < 2018.1 ~ "B"
  ))
NCropW <- NCrop %>%
  mutate(Color = case_when(
    Year < 1974 | Year == 1974 ~ "A",
    Year > 1974 & Year < 2018.1 ~ "B"
  ))
NCropA <- NCrop %>%
  mutate(Color = case_when(
    Year < 1972 | Year == 1972 ~ "A",
    Year > 1972 & Year < 2018.1 ~ "B"
  ))
#################################
N4 <- ggplot()+
  geom_point(data=NCrop,aes(x = Year, y = Maize),shape=1,stroke=1.5,size =5,color = "#008EA0FF") +
  geom_point(data=NCrop,aes(x = Year, y = Rice),shape=1,stroke=1.5,size = 5,color = "#FF6F00FF") +
  geom_point(data=NCrop,aes(x = Year, y = Soybean),shape=1,stroke=1.5,size = 5,color = "#8A4198FF") +
  geom_point(data=NCrop,aes(x = Year, y = Wheat),shape=1,stroke=1.5,size = 5,color = "#C71000FF") +
  geom_point(data=NCrop,aes(x = Year, y = All),shape=1,stroke=1.5,size =5,color = "#FF95A8FF") +
  geom_smooth(data = NCropM, mapping = aes(x = Year, y =Maize), 
              method = "gam", 
              formula = y ~ x + I((x >= 1969 ) * (x - 1969)),
              color = "#008EA0FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NCropR, mapping = aes(x = Year, y =Rice), 
              method = "gam", 
              formula = y ~ x + I((x >= 1971 ) * (x - 1971)),
              color = "#FF6F00FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NCropS, mapping = aes(x = Year, y =Soybean), 
              method = "gam", 
              formula = y ~ x + I((x >= 1977 ) * (x - 1977)),
              color = "#8A4198FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NCropW, mapping = aes(x = Year, y =Wheat), 
              method = "gam", 
              formula = y ~ x + I((x >= 1974 ) * (x - 1974)),
              color = "#C71000FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = NCropA, mapping = aes(x = Year, y =All), 
              method = "gam", 
              formula = y ~ x + I((x >= 1972 ) * (x - 1972)),
              color = "#FF95A8FF", linewidth = 1.2,linetype="solid") +
  labs(x = "Year", y = "NUE (%)") +
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  theme(legend.position = c(0.5, 0.6), legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1969, linetype = "dashed", color =  "#008EA0FF",size=0.8)+
  geom_rect(aes(xmin=1968,xmax=1971,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1971, linetype = "dashed", color =  "#FF6F00FF",size=0.8)+
  geom_rect(aes(xmin=1970,xmax=1972,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1977, linetype = "dashed", color =   "#8A4198FF",size=0.8)+
  geom_rect(aes(xmin=1976,xmax=1978,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1974, linetype = "dashed", color =  "#C71000FF",size=0.8)+
  geom_rect(aes(xmin=1973,xmax=1975,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1972, linetype = "dashed", color =  "#FF95A8FF",size=0.8)+
  geom_rect(aes(xmin=1971,xmax=1973,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  coord_cartesian(xlim = c(1960, 2020),ylim = c(20,210)) +
  scale_y_continuous(breaks = c(20,70,120,170))
N4

PCrop<- read.xlsx("Source Data Fig. 2.xlsx",sheet="Fig. 2c")
Pcrop <- PCrop[PCrop$Group == "NUE", ]
fitMaize <- lm(Maize ~ Year, data=PCrop)
segmented.fitMaize <- segmented(fitMaize, seg.Z = ~Year, npsi=1)
summary(segmented.fitMaize)
plot(segmented.fitMaize, col='#F39B7FFF', lwd= 2.5)
points(Maize ~ Year, data=PCrop)
intercept(segmented.fitMaize)
slope(segmented.fitMaize)

fitRice <- lm(Rice ~ Year, data=PCrop)
segmented.fitRice <- segmented(fitRice, seg.Z = ~Year, npsi=1)
summary(segmented.fitRice)
plot(segmented.fitRice, col='#F39B7FFF', lwd= 2.5)
points(Rice ~ Year, data=PCrop)
intercept(segmented.fitRice)
slope(segmented.fitRice)

fitSoybean <- lm(Soybean ~ Year, data=PCrop)
segmented.fitSoybean <- segmented(fitSoybean, seg.Z = ~Year, npsi=1)
summary(segmented.fitSoybean)
plot(segmented.fitSoybean, col='#F39B7FFF', lwd= 2.5)
points(Soybean ~ Year, data=PCrop)
intercept(segmented.fitSoybean)
slope(segmented.fitSoybean)

fitWheat <- lm(Wheat ~ Year, data=PCrop)
segmented.fitWheat <- segmented(fitWheat, seg.Z = ~Year, npsi=1)
summary(segmented.fitWheat)
plot(segmented.fitWheat, col='#F39B7FFF', lwd= 2.5)
points(Wheat ~ Year, data=PCrop)
intercept(segmented.fitWheat)
slope(segmented.fitWheat)

fitAll <- lm(All ~ Year, data=PCrop)
segmented.fitAll <- segmented(fitAll, seg.Z = ~Year, npsi=1)
summary(segmented.fitAll)
plot(segmented.fitAll, col='#F39B7FFF', lwd= 2.5)
points(All ~ Year, data=PCrop)
intercept(segmented.fitAll)
slope(segmented.fitAll)

PCropM <- PCrop %>%
  mutate(Color = case_when(
    Year < 1975 | Year == 1975 ~ "A",
    Year > 1975 & Year < 2018.1 ~ "B"
  ))
PCropR <- PCrop %>%
  mutate(Color = case_when(
    Year < 1970 | Year == 1970 ~ "A",
    Year > 1970 & Year < 2018.1 ~ "B"
  ))
PCropS <- PCrop %>%
  mutate(Color = case_when(
    Year < 1975 | Year == 1975 ~ "A",
    Year > 1975 & Year < 2018.1 ~ "B"
  ))
PCropW <- PCrop %>%
  mutate(Color = case_when(
    Year < 1979 | Year == 1979 ~ "A",
    Year > 1979 & Year < 2018.1 ~ "B"
  ))
PCropA <- PCrop %>%
  mutate(Color = case_when(
    Year < 1975 | Year == 1975 ~ "A",
    Year > 1975 & Year < 2018.1 ~ "B"
  ))
######################################################
F1 <- ggplot()+
  geom_point(data=PCrop,aes(x = Year, y = Maize),shape=1,stroke=1.5,size =5,color = "#008EA0FF") +
  geom_point(data=PCrop,aes(x = Year, y = Rice),shape=1,stroke=1.5,size = 5,color = "#FF6F00FF") +
  geom_point(data=PCrop,aes(x = Year, y = Soybean),shape=1,stroke=1.5,size = 5,color = "#8A4198FF") +
  geom_point(data=PCrop,aes(x = Year, y = Wheat),shape=1,stroke=1.5,size = 5,color = "#C71000FF") +
  geom_point(data=PCrop,aes(x = Year, y = All),shape=1,stroke=1.5,size =5,color = "#FF95A8FF") +
  geom_smooth(data = PCropM, mapping = aes(x = Year, y =Maize), 
              method = "gam", 
              formula = y ~ x + I((x >= 1975 ) * (x - 1975)),
              color = "#008EA0FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PCropR, mapping = aes(x = Year, y =Rice), 
              method = "gam", 
              formula = y ~ x + I((x >= 1970 ) * (x - 1970)),
              color = "#FF6F00FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PCropS, mapping = aes(x = Year, y =Soybean), 
              method = "gam", 
              formula = y ~ x + I((x >= 1975 ) * (x - 1975)),
              color = "#8A4198FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PCropW, mapping = aes(x = Year, y =Wheat), 
              method = "gam", 
              formula = y ~ x + I((x >= 1979 ) * (x - 1979)),
              color = "#C71000FF", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = PCropA, mapping = aes(x = Year, y =All), 
              method = "gam", 
              formula = y ~ x + I((x >= 1975 ) * (x - 1975)),
              color = "#FF95A8FF", linewidth = 1.2,linetype="solid") +
  labs(x = "Year", y = "PUE (%)") +
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  ylim(0,80)+
  theme(legend.position = c(0.5, 0.6), legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1975, linetype = "dashed", color =  "black",size=0.8)+
  geom_rect(aes(xmin=1972,xmax=1978,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1970, linetype = "dashed", color =  "#FF6F00FF",size=0.8)+
  geom_rect(aes(xmin=1968,xmax=1972,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1979, linetype = "dashed", color =  "#C71000FF",size=0.8)+
  geom_rect(aes(xmin=1977,xmax=1981,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  coord_cartesian(xlim = c(1960, 2020),ylim = c(10,130)) +
  scale_y_continuous(breaks = c(10,40,70,100))
F1

############# Fig. 4d ###############
All1<- read.xlsx("Source Data Fig. 2.xlsx",sheet="Fig. 2d")
All1 <- All1[All1$Group == "NUE", ]
fitdeveloping <- lm(developing ~ Year, data=All1)
segmented.fitdeveloping <- segmented(fitdeveloping, seg.Z = ~Year, npsi=1)
summary(segmented.fitdeveloping)
plot(segmented.fitdeveloping, col='#F39B7FFF', lwd= 2.5)
points(developing ~ Year, data=All1)
intercept(segmented.fitdeveloping)
slope(segmented.fitdeveloping)

fitdeveloped <- lm(developed ~ Year, data=All1)
segmented.fitdeveloped <- segmented(fitdeveloped, seg.Z = ~Year, npsi=1)
summary(segmented.fitdeveloped)
plot(segmented.fitdeveloped, col='#F39B7FFF', lwd= 2.5)
points(developed ~ Year, data=All1)
intercept(segmented.fitdeveloped)
slope(segmented.fitdeveloped)
Alling <- All1 %>%
  mutate(Color = case_when(
    Year < 1977 | Year == 1977 ~ "A",
    Year > 1977 & Year < 2018.1 ~ "B"
  ))
Alled <- All1 %>%
  mutate(Color = case_when(
    Year < 1971 | Year == 1971 ~ "A",
    Year > 1971 & Year < 2018.1 ~ "B"
  ))
#################################
N4 <- ggplot()+
  geom_point(data=Alling,aes(x = Year, y = developing),shape=2,stroke=1.5,size =5,color = "#2B6AA0") +
  geom_point(data=Alled,aes(x = Year, y = developed),shape=0,stroke=1.5,size =5,color = "#D11919") +
  geom_smooth(data = Alling, mapping = aes(x = Year, y =developing), 
              method = "gam", 
              formula = y ~ x + I((x >= 1977 ) * (x - 1977)),
              color = "#2B6AA0", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = Alled, mapping = aes(x = Year, y =developed), 
              method = "gam", 
              formula = y ~ x + I((x >= 1971 ) * (x - 1971)),
              color = "#D11919", linewidth = 1.2,linetype="solid") +
  labs(x = "Year", y = "NUE (%)") +
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  theme(legend.position = "top", legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1977, linetype = "dashed", color =  "#2B6AA0",size=0.8)+
  geom_rect(aes(xmin=1976,xmax=1978,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1971, linetype = "dashed", color =  "#D11919",size=0.8)+
  geom_rect(aes(xmin=1970,xmax=1972,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  coord_cartesian(xlim = c(1950, 2030),ylim = c(20,190)) +
  scale_y_continuous(breaks = c(1960,1980,2000,2020))+
  scale_y_continuous(breaks = c(20,70,120,170))
N4

All2 <- read.xlsx("Souce Data Fig. 2.xlsx",sheet="Fig. 2d")
All2 <- All2[All2$Group == "NUE", ]
fitdeveloping <- lm(developing ~ Year, data=All2)
segmented.fitdeveloping <- segmented(fitdeveloping, seg.Z = ~Year, npsi=1)
summary(segmented.fitdeveloping)
plot(segmented.fitdeveloping, col='#F39B7FFF', lwd= 2.5)
points(developing ~ Year, data=All2)
intercept(segmented.fitdeveloping)
slope(segmented.fitdeveloping)

fitdeveloped <- lm(developed ~ Year, data=All2)
segmented.fitdeveloped <- segmented(fitdeveloped, seg.Z = ~Year, npsi=1)
summary(segmented.fitdeveloped)
plot(segmented.fitdeveloped, col='#F39B7FFF', lwd= 2.5)
points(developed ~ Year, data=All2)
intercept(segmented.fitdeveloped)
slope(segmented.fitdeveloped)

Alling <- All2 %>%
  mutate(Color = case_when(
    Year < 1975 | Year == 1975 ~ "A",
    Year > 1975 & Year < 2018.1 ~ "B"
  ))
Alled <- All2 %>%
  mutate(Color = case_when(
    Year < 1980 | Year == 1980 ~ "A",
    Year > 1980 & Year < 2018.1 ~ "B"
  ))
#################################
N4 <- ggplot()+
  geom_point(data=Alling,aes(x = Year, y = developing),shape=2,stroke=1.5,size =5,color = "#2B6AA0") +
  geom_point(data=Alled,aes(x = Year, y = developed),shape=0,stroke=1.5,size =5,color = "#D11919") +
  geom_smooth(data = Alling, mapping = aes(x = Year, y =developing), 
              method = "gam", 
              formula = y ~ x + I((x >= 1975 ) * (x - 1975)),
              color = "#2B6AA0", linewidth = 1.2,linetype="solid") +
  geom_smooth(data = Alled, mapping = aes(x = Year, y =developed), 
              method = "gam", 
              formula = y ~ x + I((x >= 1980 ) * (x - 1980)),
              color = "#D11919", linewidth = 1.2,linetype="solid") +
  labs(x = "Year", y = "PUE (%)") +
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.8),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_line(color = alpha("gray", 0.3),  size = 0.5,linetype = "solid"),
    panel.grid.minor = element_line(color = alpha("gray", 0.3), size = 0.2,linetype = "solid"),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_text(size = 23, color = "black"),
    axis.title.x = element_text(size = 25, color = "black"),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 23, color = "black"),
    axis.title.y = element_text(size = 25, color = "black")
  )+
  theme(legend.position = "top", legend.key.size = unit(0.5, "cm"))+
  geom_vline(xintercept = 1975, linetype = "dashed", color =  "#2B6AA0",size=0.8)+
  geom_rect(aes(xmin=1974,xmax=1976,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  geom_vline(xintercept = 1980, linetype = "dashed", color =  "#D11919",size=0.8)+
  geom_rect(aes(xmin=1978,xmax=1982,ymin=-Inf,ymax=Inf),fill="gray",alpha=0.3)+
  scale_y_continuous(breaks = c(1960,1980,2000,2020))+
  coord_cartesian(xlim = c(1950, 2030),ylim = c(10,120)) +
  scale_y_continuous(breaks = c(10,40,70,100))
N4

All<- read.xlsx("Source Data Fig. 2.xlsx",sheet="Fig. 2d")
All$Group <- factor(All$Group, levels = c("A","B","C","D"))
A <- All %>%
  group_by(Group1) %>%
  summarise(mean_NUE = mean(NUE,na.rm=TRUE),
            sd_NUE = sd(NUE,na.rm=TRUE),
            count = n())

P2<- ggplot(data=All,aes(x=Group1,y=NUE,group=Group1,color=Group1))+
  theme_bw()+
  geom_boxplot(aes(fill = Group1,color=Group1),alpha = 0.4,position=position_dodge(),
               width=0.6,size=0.9,outlier.colour = NA)+
  geom_jitter(alpha=0.01,size=0.01,
              position=position_jitterdodge(jitter.width = 3, 
                                            jitter.height = 0, 
                                            dodge.width = 1))+
  geom_signif(comparisons = list(c("A","B")), 
              map_signif_level = TRUE, test = "wilcox.test",color="#D11919",
              textsize = 8,
              hjust = 0.3,
              vjust = 0.05,
              y_position=170) +
  geom_signif(comparisons = list(c("C","D")), 
              map_signif_level = TRUE, test = "wilcox.test",color="#D11919",
              textsize = 8,
              hjust = 0.3,
              vjust = 0.05,
              y_position=105) +
  scale_color_manual(values = c("#D11919", "#2B6AA0","#D11919", "#2B6AA0")) +
  scale_fill_manual(values = c("#D11919", "#2B6AA0","#D11919", "#2B6AA0")) +
  ylab("NUE (%)")+
  xlab("Group")+
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.5),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_blank(),
    axis.title.x = element_blank(),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 27, color = "black"),
    axis.title.y = element_text(size = 27, color = "black"))+
  theme(legend.position="none") + 
  coord_cartesian(ylim = c(20,190)) +
  scale_y_continuous(breaks = c(20,70,120,170))
P2

All<- read.xlsx("Source Data Fig. 2.xlsx",sheet="Fig. 2d")
B <- All %>%
  group_by(Group2) %>%
  summarise(mean_PUE = mean(PUE,na.rm=TRUE),
            sd_PUE = sd(PUE,na.rm=TRUE),
            count = n())
All$Group <- factor(All$Group, levels = c("A","B","C","D"))
P2<- ggplot(data=All,aes(x=Group2,y=PUE,group=Group2,color=Group2))+
  theme_bw()+
  geom_boxplot(aes(fill = Group2,color=Group2),alpha = 0.4,position=position_dodge(),
               width=0.6,size=0.9,outlier.colour = NA)+
  geom_jitter(alpha=0.01,size=0.01,
              position=position_jitterdodge(jitter.width = 3, 
                                            jitter.height = 0, 
                                            dodge.width = 1))+
  geom_signif(comparisons = list(c("A","B")), 
              map_signif_level = TRUE, test = "wilcox.test",color="#D11919",
              textsize = 9,
              hjust = 0.3,
              vjust = 0.05,
              y_position=75) +
  geom_signif(comparisons = list(c("C","D")), 
              map_signif_level = TRUE, test = "wilcox.test",color="#D11919",
              textsize = 9,
              hjust = 0.3,
              vjust = 0.05,
              y_position=80) +
  scale_color_manual(values = c("#D11919", "#2B6AA0","#D11919", "#2B6AA0")) +
  scale_fill_manual(values = c("#D11919", "#2B6AA0","#D11919", "#2B6AA0")) +
  ylab("PUE (%)")+
  xlab("Group")+
  theme_minimal()+
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1.5),
    axis.ticks = element_line(size = 0.75, color = "black"), axis.ticks.length = unit(0.15, "cm"),
    
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    
    axis.line.x = element_line(color = "black", size = 1),
    axis.text.x = element_blank(),
    axis.title.x = element_blank(),
    
    axis.line.y = element_line(color = "black", size = 1),
    axis.text.y = element_text(size = 27, color = "black"),
    axis.title.y = element_text(size = 27, color = "black"))+
  theme(legend.position="none") + 
  coord_cartesian(ylim = c(10,120)) +
  scale_y_continuous(breaks = c(10,40,70,100))
P2
```

###Supplement
```{r}
biao1<-read_excel("相关性全.xlsx")
colnames(biao1)
biao1$NUE[biao1$NUE == 0] <- NA
biao1$PUE[biao1$PUE == 0] <- NA
biao1 <- biao1[!(is.na(biao1$NUE) & is.na(biao1$PUE)), ]

points_data <- SpatialPointsDataFrame(coords = biao1[, c("Lon", "Lat")], data = biao1)
crdref <- CRS('+proj=longlat +datum=WGS84')
proj4string(points_data)=crdref

shapefile <- "shijieditu.shp"
points_sp <- readOGR(dsn = shapefile)

result <- over(points_data, points_sp)
na_count <- sum(is.na(result$country2)) 

print(na_count)
print(names(result))

points_data$country1 <- result$country1
points_data$country2 <- result$country2
points_data$ison3 <- result$iso_n3
points_data$adm0_a3_us <- result$adm0_a3_us


biao1  <- as.data.frame(points_data)
str(biao1)
biao1$ison3 <- as.numeric(biao1$ison3)



gdp <- read_excel("人均gdp.xlsx")
str(gdp)
names(gdp)
gdp$gdp_mean <- rowMeans(gdp[, 45:67], na.rm = TRUE)
world_data <- gdp[gdp$`Country Name` == "World", ]
world_data$gdp_mean

gdp <- gdp %>%
  filter(!is.na(iso_n3))
gdp <- gdp %>%
  distinct(iso_n3, .keep_all = TRUE) 

biao1  <- left_join(biao1 , gdp %>% dplyr::select(iso_n3,  gdp_mean), by = c( "ison3"="iso_n3"))
missing_gdp_mean <- biao1[is.na(biao1$gdp_mean), ]
selected_data <- gdp %>%
  filter(iso_n3 %in% c(356, 586))
biao1$gdp_mean[is.na(biao1$gdp_mean)] <- mean(selected_data$gdp_mean, na.rm = TRUE)


Population <- read_excel("人口密度.xls")
str(Population)
names(Population)

Population  <- left_join(Population, gdp %>% dplyr::select(iso_n3,  CountryCode), by = "CountryCode" )


Population$Population_mean <- rowMeans(Population[, 44:66], na.rm = TRUE)
world_data <- Population[Population$`Country Name` == "World", ]
world_data$Population_mean
str(biao1)

Population <- Population %>%
  filter(!is.na(iso_n3))
biao1  <- left_join(biao1 , Population %>% dplyr::select(iso_n3,  Population_mean), by = c( "ison3"="iso_n3"))
missing_mean <- biao1[is.na(biao1$Population_mean), ]
selected_data <- Population %>%
  filter(iso_n3 %in% c(356, 586))
biao1$Population_mean[is.na(biao1$Population_mean)] <- mean(selected_data$Population_mean, na.rm = TRUE)


Education <- read_excel("受教育年限.xlsx")
str(Education)
names(Education)



Education$Education_mean <- rowMeans(Education[, 479:501], na.rm = TRUE)
world_data <- Education[Education$`Country Name` == "World", ]
world_data$Education_mean
str(biao1)

Education <- Education %>%
  filter(!is.na(iso3))
biao1  <- left_join(biao1 , Education %>% dplyr::select(iso3,  Education_mean), by = c( "adm0_a3_us"="iso3"))
missing_mean <- biao1[is.na(biao1$Education_mean), ]
selected_data <- Education %>%
  filter(iso3 %in% c("IND", "PAK"))
biao1$Education_mean[is.na(biao1$Education_mean)] <- mean(selected_data$Education_mean, na.rm = TRUE)



Urbanization <- read_excel("城镇化率.xlsx")
str(Urbanization)
names(Urbanization)



Urbanization$Urbanization_mean <- rowMeans(Urbanization[, 45:67], na.rm = TRUE)
world_data <- Urbanization[Urbanization$`Country Name` == "World", ]
world_data$Urbanization_mean
str(biao1)

Urbanization <- Urbanization %>%
  filter(!is.na(iso_n3))
biao1  <- left_join(biao1 , Urbanization %>% dplyr::select(iso_n3,  Urbanization_mean), by = c( "ison3"="iso_n3"))
missing_mean <- biao1[is.na(biao1$Urbanization_mean), ]
selected_data <- Urbanization %>%
  filter(iso_n3 %in% c(356, 586))
biao1$Urbanization_mean[is.na(biao1$Urbanization_mean)] <- mean(selected_data$Urbanization_mean, na.rm = TRUE)


str(biao1)
print(unique(biao1$Fertilizerplacement))
biao1 <- biao1 %>%
  dplyr::mutate(Fertilizerplacement = dplyr::recode(Fertilizerplacement,
                                                    "表施" = "Surface",
                                                    "混合处理" = "Mixed",
                                                    "深施" = "Deep",
                                                    "喷施" = "Spraying",
                                                    .default = Fertilizerplacement)) 


print(unique(biao1$Irrigationmethod))
biao1 <- biao1 %>%
  dplyr::mutate(Irrigationmethod = dplyr::recode(Irrigationmethod,
                                                 "长期淹水" = "Continuous",
                                                 "间歇性灌溉" = "Intermittent",
                                                 "滴灌" = "Drip",
                                                 "无灌溉" = "No",
                                                 .default = Irrigationmethod)) 

names(biao1)
biao <- biao1 %>%
  dplyr::select(1:2, 26:28, 32:43, 50:53)



names(biao)
biao <- biao %>%
  rename( 
    FAT= fertilizertype,  
    FAF = Fertilizerfrequency,               
    FAP= Fertilizerplacement,  
    
    IM= Irrigationmethod,  
    GDPPC = gdp_mean,                
    MYS = Education_mean,                  
    PD = Population_mean,   
    UR = Urbanization_mean
  )
save(biao, file = "biao.RData")




```
###correlation
```{r}
load("biao.RData")

names(biao)
print(unique(biao1$FAT))

biao1 <- biao %>%
  mutate(
    FAT = factor(FAT, levels = c("Inorganic", "Mixed", "Organic")) %>% as.numeric()
  )

mycol <- colorRampPalette(c("#0f2c5f", "#1f4682","#2f61a8", "#3d78b5","#4990be", "#6ea9cf", "#93c2dd","#b2d2e6",  "#d1e3ef", "#e7f1f7", 
                            "#fefefe","#fdefe7",  "#fbdeca",  "#f6c4aa", "#f0aa87", "#e2886b",  "#d36751", "#c2433e", "#af212e", "#8d1226",  "#700720"), alpha = TRUE)


crop_types <- c("Rice", "Maize", "Wheat", "Soybean")
output_dir <- "/"


for (crop in crop_types) {
  crop_data <- biao1[biao1$Croptype == crop, ]
  
  ENV <- crop_data[, c("MAT", "MAP", "ET", "AI", "IND", "OND",
                       "Sand", "Silt", "Clay", "BD", "pH", "TC", "TN", "TP", "AP",                   
                       "Tillage", "During", "Input.N", "Input.P", "Input.K", "FAT", "FAF",                                     
                       "GDPPC", "PD", "UR", "MYS")]
  RR <- crop_data[, c("NUE", "PUE")]
  
  RR <- as.data.frame(lapply(RR, as.numeric))
  ENV <- as.data.frame(lapply(ENV, as.numeric))
  
  corr_matrix <- corr.test(RR, ENV, 
                           method = 'spearman', 
                           adjust = 'BH',
                           ci = FALSE)  
  
  pdf_file <- paste0(output_dir, crop, ".pdf")
  pdf(pdf_file, width = 12, height = 4, useDingbats = FALSE)
  corrplot(corr_matrix$r, 
           method = 'ellipse', 
           order = "original",
           tl.col = "black", 
           tl.srt = 45,
           p.mat = corr_matrix$p, 
           sig.level = c(0.001, 0.01, 0.05),
           insig = "label_sig",
           pch.cex = 1.2,
           col = mycol(300)) 
  dev.off()
  message("已完成：", crop)
}

print(unique(biao1$Croptype))
```
###Random Forest
####Adjust parameters
```{r}

library(caret)
library(randomForest)
library(parallel)
library(foreach)
library(doParallel)
library(tidyr)
library(reshape2)
library(plotly)
library(purrr)
library(webshot)
library(rfPermute)
load("biao.RData")
names(biao)
biao$Tillage <- as.factor(biao$Tillage)
biao$FAT <- as.factor(biao$FAT)
biao$FAP <- as.factor(biao$FAP)
biao$IM <- as.factor(biao$IM)
str(biao) 

```
#####NUE
```{r}

biao_NUE <- biao %>%
  dplyr::select(1:20, 26:35)
biao_NUE <- biao_NUE %>%
  filter(!is.na(NUE))
```
######peise
```{r}
mycol <- colorRampPalette(c("#0f2c5f", "#1f4682","#2f61a8", "#3d78b5","#4990be", "#6ea9cf", 
                            "#e2886b",  "#d36751", "#c2433e", "#af212e", "#8d1226",  "#700720"), alpha = TRUE)
mycol <- colorRampPalette(c( "#1f4682", "#3d78b5", "#93c2dd",  "#d1e3ef", "#e7f1f7", "#fdefe7",   "#f6c4aa", "#e2886b",  "#c2433e", "#8d1226"), alpha = TRUE)
mycolors <- mycol(500)

custom_colorscale <- lapply(
  seq(0, 1, length.out = length(mycolors)), 
  function(i) list(i, mycolors[round(i*(length(mycolors)-1)+1)])
)

```

######rice
```{r}


biao_NUE_rice <- biao_NUE[biao_NUE$Croptype == "Rice", ]
biao_NUE_rice <- biao_NUE_rice[, c( "ET", "Sand", "Silt", "pH", "TC", "TP","During", "Input.N", "Input.P","GDPPC","PD", "MYS", "UR", "NUE")]
biao_NUE_rice <- na.omit(biao_NUE_rice)

set.seed(123)
train <- sample(nrow(biao_NUE_rice), nrow(biao_NUE_rice)*0.8)
otu_train <- biao_NUE_rice[train, ]
otu_test <- biao_NUE_rice[-train, ]



set.seed(123)
folds <- createFolds(otu_train$NUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$NUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         NUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$NUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = custom_colorscale,
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "black", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_nue_", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 3        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results1<-rfPermute(NUE~ During+ET+Sand+Silt+pH+TC+TP+Input.N+Input.P+GDPPC+PD+MYS+UR, data = otu_train, importance=T, ntree=50, mtry=6 ,nodesize=5)
rf_results1$rf


```

######wheat
```{r}


biao_NUE_wheat <- biao_NUE[biao_NUE$Croptype == "Wheat", ]
names(biao_NUE_wheat)
biao_NUE_wheat <- biao_NUE_wheat[, c("MAP", "ET","AI","IND", "BD", "TC", "TP", "AP", "Input.N", "Input.P", "Input.K", "NUE")]
biao_NUE_wheat <- na.omit(biao_NUE_wheat)

set.seed(123)
train <- sample(nrow(biao_NUE_wheat), nrow(biao_NUE_wheat)*0.8)
otu_train <- biao_NUE_wheat[train, ]
otu_test <- biao_NUE_wheat[-train, ]



set.seed(123)
folds <- createFolds(otu_train$NUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)             


set.seed(123)
folds <- createFolds(otu_train$NUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         NUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$NUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_nue_wheat", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results3<-rfPermute(NUE~ MAP+ET+AI+IND+BD+TC+TP+AP+Input.N+Input.P+Input.K, data = otu_train, importance=T,mtry=8 , ntree=100, nodesize=10)
rf_results3$rf


```
######maize
```{r}


biao_NUE_maize <- biao_NUE[biao_NUE$Croptype == "Maize", ]
names(biao_NUE_maize)
biao_NUE_maize <- biao_NUE_maize[, c("Tillage", "During", "MAP", "ET", "Sand", "Silt", "TP",  "Input.N", "Input.P","Input.K","IND","OND" ,"FAT","GDPPC", "PD",       "MYS", "UR", "NUE")]
biao_NUE_maize <- na.omit(biao_NUE_maize)

set.seed(123)
train <- sample(nrow(biao_NUE_maize), nrow(biao_NUE_maize)*0.8)
otu_train <- biao_NUE_maize[train, ]
otu_test <- biao_NUE_maize[-train, ]



set.seed(123)
folds <- createFolds(otu_train$NUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2) 
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$NUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         NUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$NUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_nue_maize", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results5<-rfPermute(NUE~ Tillage+During+MAP+ET+Sand+Silt+TP+Input.N+Input.P+Input.K+IND+OND+FAT+GDPPC+ PD+MYS+UR, data = otu_train, importance=T,mtry=10 , ntree=400, nodesize=1)
rf_results5$rf


```
######soy
```{r}


biao_NUE_soybean <- biao_NUE[biao_NUE$Croptype == "Soybean", ]
names(biao_NUE_soybean)
biao_NUE_soybean <- biao_NUE_soybean[, c("Tillage","During", "MAP",  "Silt","Clay", "TP","AP", "Input.N", "Input.P","IND", "GDPPC","PD","UR","NUE")]
biao_NUE_soybean <- na.omit(biao_NUE_soybean)

set.seed(123)
train <- sample(nrow(biao_NUE_soybean), nrow(biao_NUE_soybean)*0.8)
otu_train <- biao_NUE_soybean[train, ]
otu_test <- biao_NUE_soybean[-train, ]



set.seed(123)
folds <- createFolds(otu_train$NUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              

set.seed(123)
folds <- createFolds(otu_train$NUE, k = 10)  

params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         NUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$NUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_nue_soybean", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results7<-rfPermute(NUE~ Tillage+During+MAP+Silt+Clay+TP+AP+Input.N+Input.P+IND+GDPPC+PD+UR, data = otu_train, importance=T,mtry=12 , ntree=50, nodesize=1)
rf_results7$rf

```
#####PUE
```{r}

names(biao)
biao_PUE <- biao %>%
  dplyr::select(1:19, 21, 26:35)
biao_PUE <- biao_PUE %>%
  filter(!is.na(PUE))
```

######rice
```{r}


biao_PUE_rice <- biao_PUE[biao_PUE$Croptype == "Rice", ]
biao_PUE_rice <- biao_PUE_rice[, c( "MAT",  "Sand", "Silt","Clay", "BD", "AP","During", "Input.P", "PD","UR", "PUE")]
biao_PUE_rice <- na.omit(biao_PUE_rice)

set.seed(123)
train <- sample(nrow(biao_PUE_rice), nrow(biao_PUE_rice)*0.8)
otu_train <- biao_PUE_rice[train, ]
otu_test <- biao_PUE_rice[-train, ]



set.seed(123)
folds <- createFolds(otu_train$PUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$PUE, k = 10)  

params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         PUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$PUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  
global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = custom_colorscale,
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "black", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_pue_", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 3       
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results2<-rfPermute(PUE~ MAT+Sand+Silt+Clay+BD+AP+During+Input.P+PD+UR, data = otu_train, importance=T, mtry=8 ,ntree=150, nodesize=5)
rf_results2$rf


```

######wheat
```{r}


biao_PUE_wheat <- biao_PUE[biao_PUE$Croptype == "Wheat", ]
names(biao_PUE_wheat)
biao_PUE_wheat <- biao_PUE_wheat[, c("MAP", "ET","AI","IND", "OND","TC", "TP", "AP", "Input.N", "Input.P","FAT" ,"GDPPC" , "MYS","PUE")]
biao_PUE_wheat <- na.omit(biao_PUE_wheat)

set.seed(123)
train <- sample(nrow(biao_PUE_wheat), nrow(biao_PUE_wheat)*0.8)
otu_train <- biao_PUE_wheat[train, ]
otu_test <- biao_PUE_wheat[-train, ]
str(otu_train)


set.seed(123)
folds <- createFolds(otu_train$PUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$PUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         PUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$PUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_PUE_wheat", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results4<-rfPermute(PUE~MAP+ET+AI+IND+OND+TC+TP+AP+Input.N+Input.P+FAT+GDPPC+MYS, data = otu_train, importance=T,mtry=12 , ntree=100, nodesize=1)
rf_results4$rf


```

######maize
```{r}


biao_PUE_maize <- biao_PUE[biao_PUE$Croptype == "Maize", ]
names(biao_PUE_maize)
biao_PUE_maize <- biao_PUE_maize[, c("Tillage", "MAP","AI","IND","OND", "Silt","Clay","pH","TN", "TP", "AP", "Input.P","FAT", "PD", "UR", "PUE")]
biao_PUE_maize <- na.omit(biao_PUE_maize)

set.seed(123)
train <- sample(nrow(biao_PUE_maize), nrow(biao_PUE_maize)*0.8)
otu_train <- biao_PUE_maize[train, ]
otu_test <- biao_PUE_maize[-train, ]



set.seed(123)
folds <- createFolds(otu_train$PUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$PUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         PUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$PUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_PUE_maize", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(123)
rf_results6<-rfPermute(PUE~ Tillage+MAP+AI+IND+OND+Silt+Clay+pH+TN+TP+AP+Input.P+FAT+PD+UR, data = otu_train, importance=T,mtry=4 , ntree=100, nodesize=10)
rf_results6$rf


```
######soy
```{r}


biao_PUE_soybean <- biao_PUE[biao_PUE$Croptype == "Soybean", ]
names(biao_PUE_soybean)
biao_PUE_soybean <- biao_PUE_soybean[, c("ET","AI","OND", "Sand" ,"Clay", "TN", "Input.P","PUE")]
biao_PUE_soybean <- na.omit(biao_PUE_soybean)

set.seed(666)
train <- sample(nrow(biao_PUE_soybean), nrow(biao_PUE_soybean)*0.8)
otu_train <- biao_PUE_soybean[train, ]
otu_test <- biao_PUE_soybean[-train, ]



set.seed(123)
folds <- createFolds(otu_train$PUE, k=10)
accuracies <- vector()


mtry_values <- seq(2, ncol(otu_train) - 1, by = 2)  
ntree_values <- seq(50, 500, by = 50)        
nodesize_values <- c(1,5, 10, 15, 20)              


set.seed(123)
folds <- createFolds(otu_train$PUE, k = 10)  


params_grid <- expand.grid(
  mtry = mtry_values,
  ntree = ntree_values,
  nodesize = nodesize_values
)


cl <- makeCluster(detectCores() - 1)  
registerDoParallel(cl)


results <- foreach(i = 1:nrow(params_grid), .combine = rbind, 
                   .packages = c("randomForest", "caret")) %dopar% {
                     
                     current_params <- params_grid[i, ]
                     fold_metrics <- vector()
                     
                     
                     for (j in 1:10) {
                       train_data <- otu_train[-folds[[j]], ]
                       test_data <- otu_train[folds[[j]], ]
                       set.seed(123)
                       
                       model <- randomForest(
                         PUE ~ .,
                         data = train_data,
                         mtry = current_params$mtry,
                         ntree = current_params$ntree,
                         nodesize = current_params$nodesize
                       )
                       
                       
                       pred <- predict(model, test_data)
                       metric_value <- sqrt(mean((pred - test_data$PUE)^2))   
                       fold_metrics <- c(fold_metrics, metric_value)
                     }
                     
                     
                     data.frame(
                       mtry = current_params$mtry,
                       ntree = current_params$ntree,
                       nodesize = current_params$nodesize,
                       RMSE = mean(fold_metrics)
                     )
                   }


stopCluster(cl)
best_params <- results[which.min(results$RMSE), ]
print(best_params)



nodesize_values <- unique(results$nodesize)  


global_zmin <- min(results$RMSE)
global_zmax <- max(results$RMSE)


for (nsize in nodesize_values) {
  
  subset_data <- results[results$nodesize == nsize, ]
  
  
  fig <- plot_ly(
    data = subset_data,
    x = ~mtry,
    y = ~ntree,
    z = ~RMSE,
    type = "contour",
    zmin = global_zmin,
    zmax = global_zmax,
    colorscale = "Viridis",
    contours = list(
      showlabels = TRUE,
      labelfont = list(color = "white", size = 12),
      coloring = "heatmap"
    )
  ) 
  
  
  output_dir <- "/"
  potu_train_filename <- paste0("plotly_PUE_soybean", nsize, ".pdf")
  
  
  html_file <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(fig, html_file, selfcontained = TRUE)
  
  
  webshot::webshot(
    url = html_file,
    file = file.path(output_dir, potu_train_filename),
    vwidth = 400,   
    vheight = 250,
    delay = 2        
  )
  
  
  file.remove(html_file)
}

set.seed(666)
rf_results8<-rfPermute(PUE~ ET+AI+OND+Sand+Clay+TN+Input.P, data = otu_train, importance=T,mtry=2 , ntree=50, nodesize=15)
rf_results8$rf

```
##Random Forest Plotting
###NUE
####rice
```{r}

rf_results1$rf
predictor_var1<- data.frame(importance(rf_results1, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results1$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot=ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+0.5, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 12)) +
  scale_y_continuous(breaks = seq(0, 12, by = 4))+
  annotate("text",label = "italic(R) ^ 2 == 5 *'9.1 %'",
           parse = TRUE,x=4,y=9,size=10)+
  annotate("text",label = "italic(MSR) == 100",
           parse = TRUE,x=4,y=11,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))

ggsave(
  filename = paste0("riceN.pdf"),
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)
predict_NUE1 <- predict(rf_results1, otu_train)
otu_train$predictNUE <- predict_NUE1
otu_train$type <- "A"
predict_NUE2 <- predict(rf_results1, otu_test)
otu_test$predictNUE <- predict_NUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


p_plot<- ggplot(biao,aes(x=NUE,y=predictNUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=NUE,y=predictNUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ scale_x_continuous( limits = c(0, 100),breaks = c(0,30, 60, 90), 
                                    labels = c(0,30, 60, 90)) +
  coord_cartesian(ylim = c(0, 90)) + scale_y_continuous( breaks = c(0,30, 60, 90), 
                                                         labels = c(0,30, 60, 90)) +
  xlab("NUE (%)")+ylab("Predict NUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "riceN_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)

```
####wheat
```{r}

rf_results3$rf
predictor_var1<- data.frame(importance(rf_results3, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results3$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+1, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 23)) +
  annotate("text",label = "italic(R) ^ 2 == 4 *'4.7 %'",
           parse = TRUE,x=4,y=22, parse = TRUE,size=10)+
  annotate("text",label = "italic(MSR) == 346",
           parse = TRUE,x=4,y=16,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))

ggsave(
  filename = "wheatN.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_NUE1 <- predict(rf_results3, otu_train)
otu_train$predictNUE <- predict_NUE1
otu_train$type <- "A"
predict_NUE2 <- predict(rf_results3, otu_test)
otu_test$predictNUE <- predict_NUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)



p_plot<-  ggplot(biao,aes(x=NUE,y=predictNUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=NUE,y=predictNUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 125),ylim = c(0, 90)) +
  scale_x_continuous(breaks = c(0,40, 80, 120), labels = c(0,40, 80, 120)) +
  scale_y_continuous( breaks = c(0,30, 60, 90), labels = c(0,30, 60, 90)) +
  xlab("NUE (%)")+ylab("Predict NUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(legend.position="")+
  theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "wheatN_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```

####maize
```{r}
rf_results5$rf
predictor_var1<- data.frame(importance(rf_results5, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results5$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+1, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 32)) +
  annotate("text",label = "italic(R) ^ 2 == 6 *'8.3 %'",
           parse = TRUE,x=4,y=32, parse = TRUE,size=10)+
  annotate("text",label = "italic(MSR) == 192",
           parse = TRUE,x=4,y=27,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))
ggsave(
  filename = "maizeN.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_NUE1 <- predict(rf_results5, otu_train)
otu_train$predictNUE <- predict_NUE1
otu_train$type <- "A"
predict_NUE2 <- predict(rf_results5, otu_test)
otu_test$predictNUE <- predict_NUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


p_plot<- ggplot(biao,aes(x=NUE,y=predictNUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=NUE,y=predictNUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 152),ylim = c(0, 132)) +
  scale_x_continuous(breaks = c(0,50, 100, 150), labels = c(0,50, 100, 150)) +
  scale_y_continuous( breaks = c(0,40, 80, 120), labels = c(0,40, 80, 120)) +
  xlab("NUE (%)")+ylab("Predict NUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "maizeN_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```
####Soybean
```{r}
rf_results7$rf
predictor_var1<- data.frame(importance(rf_results7, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results7$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+0.3, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 6)) +
  annotate("text",label = "italic(R) ^ 2 == 5 *'3.6 %'",
           parse = TRUE,x=4,y=5, size=10)+
  annotate("text",label = "italic(MSR) == 533",
           parse = TRUE,x=4,y=4,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))
ggsave(
  filename = "SoybeanN.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_NUE1 <- predict(rf_results7, otu_train)
otu_train$predictNUE <- predict_NUE1
otu_train$type <- "A"
predict_NUE2 <- predict(rf_results7, otu_test)
otu_test$predictNUE <- predict_NUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


p_plot<- ggplot(biao,aes(x=NUE,y=predictNUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=NUE,y=predictNUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 192),ylim = c(0, 175)) +
  scale_x_continuous(breaks = c(0,60, 120, 180), labels = c(0,60, 120, 180)) +
  scale_y_continuous( breaks = c(0,50, 100, 150), labels = c(0,50, 100, 150)) +
  xlab("NUE (%)")+ylab("Predict NUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "Soybean_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```
###PUE
####rice
```{r}

rf_results2$rf

predictor_var1<- data.frame(importance(rf_results2, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results2$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot=ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+1, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 37)) +
  annotate("text",label = "italic(R) ^ 2 == 8 *'3.3 %'",
           parse = TRUE,x=4,y=33, parse = TRUE,size=10)+
  annotate("text",label = "italic(MSR) == 91",
           parse = TRUE,x=4,y=27,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))

ggsave(
  filename = paste0("riceP.pdf"),
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)
predict_PUE1 <- predict(rf_results2, otu_train)
otu_train$predictPUE <- predict_PUE1
otu_train$type <- "A"
predict_PUE2 <- predict(rf_results2, otu_test)
otu_test$predictPUE <- predict_PUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)



p_plot<- ggplot(biao,aes(x=PUE,y=predictPUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=PUE,y=predictPUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 100),ylim = c(0, 95)) +
  scale_x_continuous(breaks = c(0,30, 60, 90), labels = c(0,30, 60, 90)) +
  scale_y_continuous( breaks = c(0,30, 60, 90), labels = c(0,30, 60, 90)) +
  xlab("PUE (%)")+ylab("Predict PUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "riceP_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)

```
####wheat
```{r}

rf_results4$rf

predictor_var1<- data.frame(importance(rf_results4, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results4$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+0.6, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 14)) +
  annotate("text",label = "italic(R) ^ 2 == 6 *'4.5 %'",
           parse = TRUE,x=4,y=14, parse = TRUE,size=10)+
  annotate("text",label = "italic(MSR) == 71.2",
           parse = TRUE,x=4,y=11,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))

ggsave(
  filename = "wheatP.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_PUE1 <- predict(rf_results4, otu_train)
otu_train$predictPUE <- predict_PUE1
otu_train$type <- "A"
predict_PUE2 <- predict(rf_results4, otu_test)
otu_test$predictPUE <- predict_PUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)



p_plot<-  ggplot(biao,aes(x=PUE,y=predictPUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=PUE,y=predictPUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 75),ylim = c(0, 64)) +
  scale_x_continuous(breaks = c(0,20, 40, 60), labels = c(0,20, 40, 60)) +
  scale_y_continuous( breaks = c(0,20, 40, 60), labels = c(0,20, 40, 60)) +
  xlab("PUE (%)")+ylab("Predict PUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "wheatP_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```

####maize
```{r}
rf_results6$rf

predictor_var1<- data.frame(importance(rf_results6, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results6$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1


col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+0.5, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 12)) +scale_y_continuous(breaks = seq(0, 12, by = 4))+
  annotate("text",label = "italic(R) ^ 2 == 5 *'6.3 %'",
           parse = TRUE,x=4,y=11, parse = TRUE,size=10)+
  annotate("text",label = "italic(MSR) == 337",
           parse = TRUE,x=4,y=8,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))
ggsave(
  filename = "maizeP.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_PUE1 <- predict(rf_results6, otu_train)
otu_train$predictPUE <- predict_PUE1
otu_train$type <- "A"
predict_PUE2 <- predict(rf_results6, otu_test)
otu_test$predictPUE <- predict_PUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


p_plot<- ggplot(biao,aes(x=PUE,y=predictPUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=PUE,y=predictPUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 168),ylim = c(0, 124)) +
  scale_x_continuous(breaks = c(0,50, 100, 150), labels = c(0,50, 100, 150)) +
  scale_y_continuous( breaks = c(0,40, 80, 120), labels = c(0,40, 80, 120)) +
  xlab("PUE (%)")+ylab("Predict PUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "maizeP_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```
####Soybean
```{r}
rf_results8$rf

predictor_var1<- data.frame(importance(rf_results8, scale = TRUE), check.names = FALSE)
predictor_sig1<-as.data.frame((rf_results8$pval)[,,2])
colnames(predictor_sig1)<-c("sig","other")
df_pre1<-cbind(predictor_var1,predictor_sig1)
df_pre1

df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`>=0.05&df_pre1$`%IncMSE.pval`<0.1]<-" "
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.05]<-"*"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.01]<-"**"
df_pre1$`sig`[df_pre1$`%IncMSE.pval`<0.001]<-"***"

rankImportance <- df_pre1 %>%
  mutate(Rank = paste0('#',dense_rank(desc(df_pre1$`%IncMSE`))))
varImportance <- data.frame(Variables = row.names(rankImportance))
rankImportance1 <- cbind.data.frame(rankImportance,varImportance)
rankImportance1



col <- colorRampPalette(c("grey", "#4477AA"))
x1 = reorder(rankImportance1$Variables, rankImportance1$`%IncMSE`)
p_plot<- ggplot(rankImportance1, aes(x = x1, y = `%IncMSE`,fill=x1))+
  geom_bar(stat='identity',alpha=1,width=0.75)+
  scale_fill_manual(values = col(length(unique(x1))))+
  labs(x = ' ') +
  geom_text(aes(label = rankImportance1$`sig`,y= rankImportance1$`%IncMSE`+0.3, x =Variables),vjust = 0.6,size=14)+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=30),axis.text.x = element_text(color="black",size=30),axis.title.y = element_text(size=30),axis.title.x = element_text(size=30))+
  theme(panel.grid=element_blank())+
  ylab('%IncMSE')+
  theme(axis.text.x = element_text(angle=45, hjust=1, vjust=1))+coord_cartesian(ylim = c(0, 7.4)) +
  annotate("text",label = "italic(R) ^ 2 == 4 *'1.7 %'",
           parse = TRUE,x=4,y=7, size=10)+
  annotate("text",label = "italic(MSR) == 42.4",
           parse = TRUE,x=4,y=6,size=10)+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+ 
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))
ggsave(
  filename = "SoybeanP.pdf",
  plot = p_plot,
  width = 9.2,             
  height = 6,            
  device = cairo_pdf
)

predict_PUE1 <- predict(rf_results8, otu_train)
otu_train$predictPUE <- predict_PUE1
otu_train$type <- "A"
predict_PUE2 <- predict(rf_results8, otu_test)
otu_test$predictPUE <- predict_PUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


p_plot<- ggplot(biao,aes(x=PUE,y=predictPUE,group=type,color=type))+
  geom_point(shape=21,alpha = 0.8,size=9, stroke = 0.4) +
  scale_color_manual(values = c("#C71000FF", "#008EA0FF")) +
  scale_fill_manual(values = c("#C71000FF", "#008EA0FF")) +
  geom_smooth(aes(color = type), method = "lm", size = 1.5, 
              formula = y ~ poly(x, 1, raw = TRUE))+
  geom_abline(intercept = 0, slope = 1, color = "gray50", linetype = "dashed", size = 1.5) + 
  stat_poly_eq(aes(x=PUE,y=predictPUE,label = paste(..rr.label..,sep="*\", \"*")),
               formula = y ~ poly(x, 1, raw = TRUE), parse = T,size=11, 
               label.x = c( 0.4, 0.4),
               label.y = c( 0.15, 0.03), hjust = 0, vjust = c( 0, 0))+ 
  theme_test()+ coord_cartesian(xlim = c(0, 41),ylim = c(0, 35)) +
  scale_x_continuous(breaks = c(0,10, 20, 30, 40), labels = c(0,10, 20, 30, 40)) +
  scale_y_continuous( breaks = c(0,10, 20, 30), labels = c(0,10, 20, 30)) +
  xlab("PUE (%)")+ylab("Predict PUE (%)")+
  theme(legend.position = "none")+
  theme_bw()+
  theme(axis.text.y = element_text(color="black",size=32),axis.text.x = element_text(color="black",size=32),axis.title.y = element_text(size=32),axis.title.x = element_text(size=32))+
  theme(panel.grid=element_blank())+
  theme(axis.ticks = element_line(size = 1.2, color = "black"), axis.ticks.length = unit(0.2, "cm"))+
  theme(legend.position="")+theme(panel.border = element_rect(fill=NA,color="black", size=2, linetype="solid"))+
  theme(
    panel.background = element_rect(fill = "transparent",colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.background = element_rect(fill = "transparent",colour = NA))+ 
  theme(plot.margin = ggplot2::margin(r = 0.3, unit = "cm"))
ggsave(
  filename = "SoybeanP_point.pdf",
  plot = p_plot,
  width = 6,             
  height = 6,            
  device = cairo_pdf
)
```
####save
```{r}
rf_results1$rf
rf_results2$rf
rf_results3$rf
rf_results4$rf
rf_results5$rf
rf_results6$rf
rf_results7$rf
rf_results8$rf
save(rf_results1, 
     rf_results2, 
     rf_results3, 
     rf_results4, 
     rf_results5, 
     rf_results6, 
     rf_results7, 
     rf_results8,
     file = "random_forest_models.RData")
```
####Circle Proportion Chart
```{r}


category_list <- list(
  climate = c("MAT", "MAP", "ET", "AI", "IND", "OND"),
  soil = c("Sand", "Silt", "Clay", "BD", "pH", "TC", "TN", "TP", "AP"),
  management = c("Tillage", "During", "Input.N", "Input.P", "Input.K", "FAT", "FAF"),
  economy = c("GDPPC", "PD", "UR", "MYS")
)


result_df <- as.data.frame(t(
  sapply(list(rice_NUE = biao_NUE_rice, wheat_NUE = biao_NUE_wheat, 
              maize_NUE = biao_NUE_maize, soybean_NUE = biao_NUE_soybean,
              rice_PUE = biao_PUE_rice, wheat_PUE = biao_PUE_wheat, 
              maize_PUE = biao_PUE_maize, soybean_PUE = biao_PUE_soybean),
         function(df) {
           counts <- sapply(category_list, function(vars) 
             sum(colnames(df) %in% vars))
           round(counts / sum(counts) * 100, 1)
         })
))


result_df <- cbind(Crop = rownames(result_df), result_df)
rownames(result_df) <- NULL

library(dplyr)
library(ggplot2)
library(tidyr)
library(purrr)


mycols <- c("#4690d9", "#f7c365", "#61cb96", "#fd7fd2")  
create_donut <- function(crop_data) {
  
  
  plot_data <- crop_data %>%
    pivot_longer(
      cols = -Crop,
      names_to = "category",
      values_to = "value"
    ) %>%
    mutate(
      category = factor(case_when(
        category == "climate" ~ "气候",
        category == "soil" ~ "土壤",
        category == "management" ~ "耕作",
        category == "economy" ~ "经济"
      ), levels = c("气候", "土壤", "耕作", "经济")),
      proportion = value / sum(value) * 100  
    )
  
  
  label_data <- plot_data %>% 
    arrange(desc(category)) %>%
    mutate(
      cumulative = cumsum(proportion),
      position = cumulative - 0.5 * proportion
    )
  
  
  ggplot(plot_data, aes(x = 2, y = proportion, fill = category)) +
    geom_col(width = 1, color = "white") +
    geom_text(
      data = label_data,
      aes(y = position, label = paste0(round(proportion, 1), "%")),
      color = "white",
      size = 6
    ) +
    coord_polar(theta = "y") +
    scale_fill_manual(values = mycols) +
    xlim(0.1, 2.5) +
    labs(title = unique(crop_data$Crop)) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 12),
      legend.position = "none",
      plot.background = element_rect(fill = "transparent", color = NA)
    )
}


result_df %>% 
  split(.$Crop) %>% 
  walk(~ ggsave(
    filename = paste0("plot_", .x$Crop, ".pdf"),
    plot = create_donut(.x),
    device = "pdf",
    width = 6,
    height = 6,
    units = "in",
    bg = "transparent"
  ))

set.seed(123)
train <- sample(nrow(biao_NUE_rice), nrow(biao_NUE_rice)*0.8)
otu_train <- biao_NUE_rice[train, ]
otu_test <- biao_NUE_rice[-train, ]

```
####Calculate the p-value
```{r}
library(broom)





set.seed(123)
train <- sample(nrow(biao_NUE_rice), nrow(biao_NUE_rice)*0.8)
otu_train <- biao_NUE_rice[train, ]
otu_test <- biao_NUE_rice[-train, ]

predict_NUE1 <- predict(rf_results1, otu_train)
otu_train$predictNUE <- predict_NUE1
otu_train$type <- "A"
predict_NUE2 <- predict(rf_results1, otu_test)
otu_test$predictNUE <- predict_NUE2
otu_test$type <- "B"
biao<- bind_rows(otu_train, otu_test)


results <- biao %>%
  group_by(type) %>%
  do({
    model <- lm(NUE ~ predictNUE, data = .)
    p_val <- tidy(model)$p.value[tidy(model)$term == "predictNUE"]
    
    data.frame(
      R_squared = glance(model)$r.squared,
      p_value = p_val,
      Significance = case_when(
        p_val <= 0.001 ~ "***",       
        p_val <= 0.01  ~ "**",
        p_val <= 0.05  ~ "*",
        TRUE           ~ "ns"         
      )
    )
  })

library(tidyverse)
library(randomForest)

library(tidyverse)
library(randomForest)

dataset_model_mapping <- c(
  "biao_NUE_rice" = "rf_results1",
  "biao_NUE_wheat" = "rf_results3",
  "biao_NUE_maize" = "rf_results5",
  "biao_NUE_soybean" = "rf_results7",
  "biao_PUE_rice" = "rf_results2",
  "biao_PUE_wheat" = "rf_results4",
  "biao_PUE_maize" = "rf_results6",
  "biao_PUE_soybean" = "rf_results8"
)


final_results <- data.frame()


for (dataset_name in names(dataset_model_mapping)) {
  
  
  dataset <- get(dataset_name)
  model_name <- dataset_model_mapping[[dataset_name]]
  rf_model <- get(model_name)$rf  
  
  
  set.seed(ifelse(dataset_name == "biao_PUE_soybean", 666, 123))
  
  
  train_index <- sample(nrow(dataset), size = nrow(dataset)*0.8)
  otu_train <- dataset[train_index, ]
  otu_test <- dataset[-train_index, ]
  
  
  otu_train$predictNUE <- predict(rf_model, newdata = otu_train)
  otu_train$type <- "Train"
  
  otu_test$predictNUE <- predict(rf_model, newdata = otu_test)
  otu_test$type <- "Test"
  
  
  combined_data <- bind_rows(otu_train, otu_test)
  
  
  performance_metrics <- lapply(c("Train", "Test"), function(data_type) {
    subset_data <- combined_data %>% filter(type == data_type)
    
    
    if(grepl("NUE", dataset_name)) {
      formula <- NUE ~ predictNUE  
    } else {
      formula <- PUE ~ predictNUE 
    }
    
    
    model <- lm(formula, data = subset_data)
    
    
    data.frame(
      Dataset = dataset_name,
      Model = model_name,
      DataType = data_type,
      R2 = round(summary(model)$r.squared, 3),
      RMSE = round(sqrt(mean(residuals(model)^2)), 2),
      p.value = format.pval(coef(summary(model))[2,4], eps = 0.001),
      stringsAsFactors = FALSE
    )
  })
  
  
  final_results <- rbind(final_results, do.call(rbind, performance_metrics))
}


final_results <- final_results %>%
  mutate(Significance = case_when(
    p.value <= 0.001 ~ "***",       
    p.value <= 0.01  ~ "**",
    p.value <= 0.05  ~ "*",
    TRUE           ~ "ns"        
  )) %>%
  select(Dataset, Model, DataType, R2, RMSE, p.value, Significance)


```
##Predictive Mapping
###Resampling
```{r}


input_folder <- "/"
output_folder <- "/"

tif_files <- list.files(path = input_folder, pattern = "\\.tif$", full.names = TRUE)

for (tif_file in tif_files) {
  raster_data <- rast(tif_file)  
  target_raster <- rast(ncols = 4320, nrows = 2160, xmin = -180, xmax = 180, ymin = -90, ymax = 90, crs = crs(raster_data))
  
  resampled_raster <- terra::resample(raster_data, target_raster, method = "average")
  
  output_file <- file.path(output_folder, basename(tif_file))
  
  writeRaster(resampled_raster, output_file, overwrite = TRUE)
}


raster_data <- rast("AP30.tif")
window_matrix <- matrix(1, nrow=11, ncol=11)
filled_raster <- focal(
  raster_data,
  w = window_matrix, 
  fun = mean,
  na.policy = "only",  
  na.rm = TRUE,
  pad = TRUE          
)


max_iter <- 5
for (i in 1:max_iter) {
  filled_raster <- focal(
    filled_raster,
    w = window_matrix,  
    fun = mean,
    na.policy = "only",
    na.rm = TRUE
  )
  if (!any(is.na(values(filled_raster)))) break
}
writeRaster(filled_raster,"AP.tif")


raster_data <- rast("TC30.tif")
window_matrix <- matrix(1, nrow=11, ncol=11)
filled_raster <- focal(
  raster_data,
  w = window_matrix, 
  fun = mean,
  na.policy = "only",  
  na.rm = TRUE,
  pad = TRUE           
)


max_iter <- 5
for (i in 1:max_iter) {
  filled_raster <- focal(
    filled_raster,
    w = window_matrix,  
    fun = mean,
    na.policy = "only",
    na.rm = TRUE
  )
  if (!any(is.na(values(filled_raster)))) break
}
writeRaster(filled_raster,"TC.tif")
plot(filled_raster, col = hcl.colors(100, "Blues"))
plot(raster_data, col = hcl.colors(100, "Blues"))



raster_data <- rast("TP30.tif")
window_matrix <- matrix(1, nrow=11, ncol=11)
filled_raster <- focal(
  raster_data,
  w = window_matrix, 
  fun = mean,
  na.policy = "only",  
  na.rm = TRUE,
  pad = TRUE           
)


max_iter <- 5
for (i in 1:max_iter) {
  filled_raster <- focal(
    filled_raster,
    w = window_matrix,  
    fun = mean,
    na.policy = "only",
    na.rm = TRUE
  )
  if (!any(is.na(values(filled_raster)))) break
}
writeRaster(filled_raster,"TP.tif")

names(joined_data)
d1 <- joined_data[c("x", "y", "Input.N.y")]
r <- rast(d1, type="xyz")
plot(r)
```

###Create a Raster
```{r}

folder_path <- "/"

tif_files <- list.files(path = folder_path, pattern = "\\.tif$", full.names = TRUE)


for (tif_file in tif_files) {
  
  start_time <- Sys.time()
  
  
  raster_data <- raster(tif_file)
  
  extracted_values <- extract(raster_data, points_data)
  
  
  column_name <- gsub("\\.tif$", "", basename(tif_file))  
  points_data[[column_name]] <- extracted_values
  
  
  end_time <- Sys.time()
  
  
  cat("File:", tif_file, "\n")
  cat("Start time:", start_time, "\n")
  cat("End time:", end_time, "\n")
  cat("Duration:", difftime(end_time, start_time, units = "secs"), "seconds\n\n")
}

points_data <- points_data[!(is.na(points_data$maize_area) & 
                               is.na(points_data$rice_area) & 
                               is.na(points_data$soybean_area) & 
                               is.na(points_data$wheat_area)), ]



```
###Extract
```{r}

folder_path <- "/"
tif_files <- list.files(path = folder_path, pattern = "\\.tif$", full.names = TRUE)
extracted_values_list <- list()



initial_buffer <- 1000
buffer_multipliers <- c(10, 100, 1000, 10000)


for (tif_file in tif_files) {
  start_time <- Sys.time()  
  raster_data <- rast(tif_file)
  extracted_values <- terra::extract(raster_data, new_points_sp)
  
  for (multiplier in buffer_multipliers) {
    na_index <- is.na(extracted_values[, 2]) 
    if (any(na_index)) {
      
      buffered_points <- buffer(new_points_sp[na_index, ], width = initial_buffer * multiplier)
      
      buffered_extracted_values <- terra::extract(raster_data, buffered_points, fun = mean, na.rm = TRUE)
      
      extracted_values[na_index, 2] <- buffered_extracted_values[, 2] 
    } else {
      break  
    }
  }
  
  
  column_name <- gsub("\\.tif$", "", basename(tif_file))  
  new_points_sp[[column_name]] <- extracted_values[, 2]
  end_time <- Sys.time()  
  
  
  cat("File:", tif_file, "\n")
  cat("Start time:", start_time, "\n")
  cat("End time:", end_time, "\n")
  cat("Duration:", difftime(end_time, start_time, units = "secs"), "seconds\n\n")
}


cc <-  as.data.frame(new_points_sp)  
names(cc)
colSums(is.na(cc))



save(new_points_sp, 
     file = "raster.RData")

load("raster.RData")
biao1  <- as.data.frame(new_points_sp)
save(biao1, file = "raster1.RData")
load("raster1.RData")

```
####Modify
```{r}

load("raster1.RData")
names(biao1)
biao1 <- biao1 %>%
  mutate(ID = row_number())

biao1 <- biao1[, !names(biao1) %in% c("country1", "country2", "ison3", "adm0_a3_us")]

points_data <- SpatialPointsDataFrame(coords = biao1[, c("x", "y")], data = biao1)
crs <- CRS("+proj=longlat +datum=WGS84")
proj4string(points_data) <- crs
shapefile <- "shijieditu.shp"
points_sp <- readOGR(dsn = shapefile)

result <- over(points_data, points_sp)


points_data$country1 <- result$country1
points_data$country2 <- result$country2
points_data$ison3 <- result$iso_n3
points_data$adm0_a3_us <- result$adm0_a3_us

biao1  <- as.data.frame(points_data)
biao1$ison3 <- as.numeric(biao1$ison3)
```

####extraction-driven economy
```{r}





gdp <- read_excel("人均gdp.xlsx")
str(gdp)
str(biao1)
names(gdp)

gdp$gdp_mean <- rowMeans(gdp[, 45:67], na.rm = TRUE)
world_data <- gdp[gdp$`Country Name` == "World", ]
world_data$gdp_mean


gdp <- gdp %>%
  filter(!is.na(iso_n3))
gdp <- gdp %>%
  distinct(iso_n3, .keep_all = TRUE) 

biao1  <- left_join(biao1 , gdp %>% dplyr::select(iso_n3,  gdp_mean), by = c( "ison3"="iso_n3"))
missing_gdp_mean <- biao1[is.na(biao1$gdp_mean), ]
print(unique(missing_gdp_mean$country1))

biao1$gdp_mean[biao1$country1 == "巴控克什米尔"] <- gdp$gdp_mean[gdp$iso_n3 == 586]
biao1$gdp_mean[biao1$country1 == "印控克什米尔"] <- gdp$gdp_mean[gdp$iso_n3 == 356]
biao1$gdp_mean[is.na(biao1$gdp_mean)] <- world_data$gdp_mean


Population <- read_excel("人口密度.xls")
str(Population)
names(Population)

Population  <- left_join(Population, gdp %>% dplyr::select(iso_n3,  CountryCode), by = "CountryCode" )


Population$Population_mean <- rowMeans(Population[, 44:66], na.rm = TRUE)
world_data <- Population[Population$`Country Name` == "World", ]
world_data$Population_mean
str(biao1)

Population <- Population %>%
  filter(!is.na(iso_n3))
biao1  <- left_join(biao1 , Population %>% dplyr::select(iso_n3,  Population_mean), by = c( "ison3"="iso_n3"))

missing_Population_mean <- biao1[is.na(biao1$Population_mean), ]
print(unique(missing_Population_mean$country1))

biao1$Population_mean[biao1$country1 == "巴控克什米尔"] <- Population$Population_mean[Population$iso_n3 == 586]
biao1$Population_mean[biao1$country1 == "印控克什米尔"] <- Population$Population_mean[Population$iso_n3 == 356]
biao1$Population_mean[is.na(biao1$Population_mean)] <- world_data$Population_mean


Education <- read_excel("受教育年限.xlsx")
str(Education)
names(Education)



Education$Education_mean <- rowMeans(Education[, 479:501], na.rm = TRUE)
str(biao1)

Education <- Education %>%
  filter(!is.na(iso3))

biao1  <- left_join(biao1 , Education %>% dplyr::select(iso3,  Education_mean), by = c( "adm0_a3_us"="iso3"))

missing_Education_mean <- biao1[is.na(biao1$Education_mean), ]
print(unique(missing_Education_mean$country1))

biao1$Education_mean[biao1$country1 == "巴控克什米尔"] <- Education$Education_mean[Education$iso3 == "PAK"]
biao1$Education_mean[biao1$country1 == "印控克什米尔"] <- Education$Education_mean[Education$iso3 == "IND"]
biao1$Education_mean[is.na(biao1$Education_mean)] <- mean(Education$Education_mean, na.rm = TRUE)





Urbanization <- read_excel("城镇化率.xlsx")
str(Urbanization)
names(Urbanization)



Urbanization$Urbanization_mean <- rowMeans(Urbanization[, 45:67], na.rm = TRUE)
str(biao1)

Urbanization <- Urbanization %>%
  filter(!is.na(iso_n3))
Urbanization <- Urbanization %>%
  distinct(iso_n3, .keep_all = TRUE) 

biao1  <- left_join(biao1 , Urbanization %>% dplyr::select(iso_n3,  Urbanization_mean), by = c( "ison3"="iso_n3"))

missing_Urbanization_mean <- biao1[is.na(biao1$Urbanization_mean), ]
print(unique(missing_Urbanization_mean$country1))


biao1$Urbanization_mean[biao1$country1 == "巴控克什米尔"] <- Urbanization$Urbanization_mean[Urbanization$iso_n3 == 586]
biao1$Urbanization_mean[biao1$country1 == "印控克什米尔"] <- Urbanization$Urbanization_mean[Urbanization$iso_n3 == 356]
biao1$Urbanization_mean[is.na(biao1$Urbanization_mean)] <- mean(Urbanization$Urbanization_mean, na.rm = TRUE)


print(unique(missing_gdp_mean$country1))
print(unique(missing_Population_mean$country1))
print(unique(missing_Education_mean$country1))
print(unique(missing_Urbanization_mean$country1))

names(biao1)
biao1$lon <-biao1$x
biao1$lat <-biao1$y

biaoIN<-read_excel("inorganic_N_deposition.xlsx")
names(biaoIN)
biaoIN <- biaoIN[, c( "latitude","longitude","mean")]
colnames(biaoIN)[colnames(biaoIN) == "mean"] <- "IND"
table1_sf <- st_as_sf(biao1, coords = c("lon", "lat"))
table2_sf <- st_as_sf(biaoIN, coords = c("longitude", "latitude"))
joined_data <- st_join(table1_sf, table2_sf, join = st_nearest_feature)



biaoON<-read_excel("organic_N_deposition.xlsx")
names(biaoON)
biaoON <- biaoON[, c( "latitude","longitude","mean")]
colnames(biaoON )[colnames(biaoON ) == "mean"] <- "OND"
table3_sf <- st_as_sf(biaoON, coords = c("longitude", "latitude"))
joined_data2 <- st_join(joined_data, table3_sf, join = st_nearest_feature)
biao <- st_drop_geometry(joined_data2)

hist(biao$TC)
```

####Extract Fertilizer by Crop
```{r}

result <- read_excel("世界地图.xlsx")
result$subregion2 <-result$subregion
result$subregion <- ifelse(result$subregion %in% c("Western Africa", "Southern Africa", "Northern Africa", "Middle Africa", "Eastern Africa"), "Africa", result$subregion)
result$subregion <- ifelse(result$subregion %in% c("Australia and New Zealand","Melanesia","Micronesia" ), "Oceania", result$subregion)
result$subregion <- ifelse(result$subregion %in% c("South-Eastern Asia"), "South-eastern Asia", result$subregion)
names(result)
names(biao)

result$iso_n3 <- as.numeric(result$iso_n3)
result1 <- distinct(result, iso_n3, .keep_all = TRUE)
biao <- left_join(biao, result1 %>% dplyr::select(iso_n3, subregion), by = c("ison3" = "iso_n3"))

biao <- biao %>%
  mutate(ID = row_number())
str(biao)
biao$ison3[biao$ison3 == "344"] <- 159
biao$ison3[biao$ison3 == "156"] <- 159
biao$country2[biao$ison3 == "159"] <- "China"
biao$ison3[biao$country1  == "法属圭亚那"] <- 254
biao$ison3[biao$country1  == "瓜德罗普"] <- 312
biao$ison3[biao$country1  == "马提尼克"] <- 474
biao$ison3[biao$country1  == "留尼汪岛"] <- 638
biao$ison3[biao$country1  == "巴控克什米尔"] <- 586
biao$ison3[biao$country1  == "印控克什米尔"] <- 356


biaoRice <- biao[, !(names(biao) %in% c("wheat", "maize", "soybean"))]
biaoWheat <- biao[, !(names(biao) %in% c("rice", "maize", "soybean"))]
biaoMaize <- biao[, !(names(biao) %in% c("wheat", "rice", "soybean"))]
biaoSoybean <- biao[, !(names(biao) %in% c("wheat", "maize", "rice"))]

biaoRice <- biaoRice[!is.na(biaoRice$rice), ]
biaoWheat <- biaoWheat[!is.na(biaoWheat$wheat), ]
biaoMaize <- biaoMaize[!is.na(biaoMaize$maize), ]
biaoSoybean <- biaoSoybean[!is.na(biaoSoybean$soybean), ]



map <- read_excel("世界地图.xlsx")
NPK_areacode <- read_excel("NPK_areacode_2018.xls")
names(NPK_areacode)
names(map)
NPK_areacode <- left_join(NPK_areacode, map %>% dplyr::select(iso_n3, adm0_a3_us,country1), by = c("ISO3N" = "adm0_a3_us"))
write.xlsx(NPK_areacode,"NPK_areacode_2018sy.xlsx")


filtered_map <- map %>%
  filter(iso_n3 %in% c(254, 312, 462, 474, 638, 728))


```
#####N
```{r}
NF <- read_excel("2018.xlsx")
print(unique(NF$Crop3))
NFrice <- NF %>% filter(Crop3 == "Rice" )
NFwheat <- NF %>% filter(Crop3 == "Wheat" )
NFmaize <- NF %>% filter(Crop3 == "Maize" )
NFsoybean <- NF %>% filter(Crop3 == "Soybean" )

names(NFrice)
unique_biao1 <- biao1 %>% 
  distinct(AreaCode, .keep_all = TRUE)
biaoRice <- left_join(biaoRice, NFrice %>% dplyr::select(AreaCode, Nrate,Area), by = c("ison3" = "AreaCode"))
unique_biao1 <- biaoRice %>% 
  distinct(ison3, .keep_all = TRUE)
write.xlsx(unique_biao1,file = "cc.xlsx")

biaoWheat <- left_join(biaoWheat, NFwheat %>% dplyr::select(AreaCode, Nrate), by = c("ison3" = "AreaCode"))
biaoMaize <- left_join(biaoMaize, NFmaize %>% dplyr::select(AreaCode, Nrate), by = c("ison3" = "AreaCode"))
biaoSoybean <- left_join(biaoSoybean, NFsoybean %>% dplyr::select(AreaCode, Nrate), by = c("ison3" = "AreaCode"))
sum(is.na(biaoRice$Nrate))
sum(is.na(biaoWheat$Nrate))
sum(is.na(biaoMaize$Nrate))
sum(is.na(biaoSoybean$Nrate))



NFriceRegion <- NFrice %>%
  group_by(Region) %>%
  summarise(N = sum(!is.na(Nrate)), 
            mean = mean(Nrate, na.rm = TRUE),
            sd = sd(Nrate, na.rm = TRUE)      
  )

NFwheatRegion <- NFwheat %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Nrate)),
    mean = mean(Nrate, na.rm = TRUE),
    sd = sd(Nrate, na.rm = TRUE)
  )

NFmaizeRegion <- NFmaize %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Nrate)),
    mean = mean(Nrate, na.rm = TRUE),
    sd = sd(Nrate, na.rm = TRUE)
  )

NFsoybeanRegion <- NFsoybean %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Nrate)),
    mean = mean(Nrate, na.rm = TRUE),
    sd = sd(Nrate, na.rm = TRUE)
  )



biaoRice <- left_join(biaoRice, NFriceRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoWheat <- left_join(biaoWheat, NFwheatRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoMaize <- left_join(biaoMaize, NFmaizeRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoSoybean <- left_join(biaoSoybean, NFsoybeanRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))

biaoRice$Nrate[is.na(biaoRice$Nrate)] <- biaoRice$mean[is.na(biaoRice$Nrate)]
biaoWheat$Nrate[is.na(biaoWheat$Nrate)] <- biaoWheat$mean[is.na(biaoWheat$Nrate)]
biaoMaize$Nrate[is.na(biaoMaize$Nrate)] <- biaoMaize$mean[is.na(biaoMaize$Nrate)]
biaoSoybean$Nrate[is.na(biaoSoybean$Nrate)] <- biaoSoybean$mean[is.na(biaoSoybean$Nrate)]



sum(is.na(biaoRice$Nrate))
sum(is.na(biaoWheat$Nrate))
sum(is.na(biaoMaize$Nrate))
sum(is.na(biaoSoybean$Nrate))

biaoRice$Nrate[is.na(biaoRice$Nrate)] <- mean(NFrice$Nrate,na.rm=TRUE)
biaoWheat$Nrate[is.na(biaoWheat$Nrate)] <- mean(NFwheat$Nrate,na.rm=TRUE)
biaoMaize$Nrate[is.na(biaoMaize$Nrate)] <- mean(NFmaize$Nrate,na.rm=TRUE)
biaoSoybean$Nrate[is.na(biaoSoybean$Nrate)] <- mean(NFsoybean$Nrate,na.rm=TRUE)

biaoRice$mean <- NULL
biaoWheat$mean <- NULL
biaoMaize$mean <- NULL
biaoSoybean$mean <- NULL

```
#####P
```{r}

PF <- read_excel("2018.xlsx")
print(unique(PF$Crop3))
PFrice <- PF %>% filter(Crop3 == "Rice" )
PFwheat <- PF %>% filter(Crop3 == "Wheat" )
PFmaize <- PF %>% filter(Crop3 == "Maize" )
PFsoybean <- PF %>% filter(Crop3 == "Soybean" )


biaoRice <- left_join(biaoRice, PFrice %>% dplyr::select(AreaCode, Prate), by = c("ison3" = "AreaCode"))
biaoWheat <- left_join(biaoWheat, PFwheat %>% dplyr::select(AreaCode, Prate), by = c("ison3" = "AreaCode"))
biaoMaize <- left_join(biaoMaize, PFmaize %>% dplyr::select(AreaCode, Prate), by = c("ison3" = "AreaCode"))
biaoSoybean <- left_join(biaoSoybean, PFsoybean %>% dplyr::select(AreaCode, Prate), by = c("ison3" = "AreaCode"))
sum(is.na(biaoRice$Prate))
sum(is.na(biaoWheat$Prate))
sum(is.na(biaoMaize$Prate))
sum(is.na(biaoSoybean$Prate))


PFriceRegion <- PFrice %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Prate)),     
    mean = mean(Prate, na.rm = TRUE),  
    sd = sd(Prate, na.rm = TRUE)      
  )

PFwheatRegion <- PFwheat %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Prate)),
    mean = mean(Prate, na.rm = TRUE),
    sd = sd(Prate, na.rm = TRUE)
  )

PFmaizeRegion <- PFmaize %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Prate)),
    mean = mean(Prate, na.rm = TRUE),
    sd = sd(Prate, na.rm = TRUE)
  )

PFsoybeanRegion <- PFsoybean %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Prate)),
    mean = mean(Prate, na.rm = TRUE),
    sd = sd(Prate, na.rm = TRUE)
  )



biaoRice <- left_join(biaoRice, PFriceRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoWheat <- left_join(biaoWheat, PFwheatRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoMaize <- left_join(biaoMaize, PFmaizeRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoSoybean <- left_join(biaoSoybean, PFsoybeanRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))

biaoRice$Prate[is.na(biaoRice$Prate)] <- biaoRice$mean[is.na(biaoRice$Prate)]
biaoWheat$Prate[is.na(biaoWheat$Prate)] <- biaoWheat$mean[is.na(biaoWheat$Prate)]
biaoMaize$Prate[is.na(biaoMaize$Prate)] <- biaoMaize$mean[is.na(biaoMaize$Prate)]
biaoSoybean$Prate[is.na(biaoSoybean$Prate)] <- biaoSoybean$mean[is.na(biaoSoybean$Prate)]


sum(is.na(biaoRice$Prate))
sum(is.na(biaoWheat$Prate))
sum(is.na(biaoMaize$Prate))
sum(is.na(biaoSoybean$Prate))


biaoRice$Prate[is.na(biaoRice$Prate)] <- mean(PFrice$Prate,na.rm=TRUE)
biaoWheat$Prate[is.na(biaoWheat$Prate)] <- mean(PFwheat$Prate,na.rm=TRUE)
biaoMaize$Prate[is.na(biaoMaize$Prate)] <- mean(PFmaize$Prate,na.rm=TRUE)
biaoSoybean$Prate[is.na(biaoSoybean$Prate)] <- mean(PFsoybean$Prate,na.rm=TRUE)

biaoRice$mean <- NULL
biaoWheat$mean <- NULL
biaoMaize$mean <- NULL
biaoSoybean$mean <- NULL


```
#####K
```{r}

KF <- read_excel("肥料K.xlsx")
print(unique(KF$Crop3))
KFrice <- KF %>% filter(Crop3 == "Rice" )
KFwheat <- KF %>% filter(Crop3 == "Wheat" )
KFmaize <- KF %>% filter(Crop3 == "Maize" )
KFsoybean <- KF %>% filter(Crop3 == "Soybean" )


biaoRice <- left_join(biaoRice, KFrice %>% dplyr::select(AreaCode, Krate), by = c("ison3" = "AreaCode"))
biaoWheat <- left_join(biaoWheat, KFwheat %>% dplyr::select(AreaCode, Krate), by = c("ison3" = "AreaCode"))
biaoMaize <- left_join(biaoMaize, KFmaize %>% dplyr::select(AreaCode, Krate), by = c("ison3" = "AreaCode"))
biaoSoybean <- left_join(biaoSoybean, KFsoybean %>% dplyr::select(AreaCode, Krate), by = c("ison3" = "AreaCode"))
sum(is.na(biaoRice$Krate))
sum(is.na(biaoWheat$Krate))
sum(is.na(biaoMaize$Krate))
sum(is.na(biaoSoybean$Krate))


KFriceRegion <- KFrice %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Krate)),      
    mean = mean(Krate, na.rm = TRUE),  
    sd = sd(Krate, na.rm = TRUE)       
  )

KFwheatRegion <- KFwheat %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Krate)),
    mean = mean(Krate, na.rm = TRUE),
    sd = sd(Krate, na.rm = TRUE)
  )

KFmaizeRegion <- KFmaize %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Krate)),
    mean = mean(Krate, na.rm = TRUE),
    sd = sd(Krate, na.rm = TRUE)
  )

KFsoybeanRegion <- KFsoybean %>%
  group_by(Region) %>%
  summarise(
    N = sum(!is.na(Krate)),
    mean = mean(Krate, na.rm = TRUE),
    sd = sd(Krate, na.rm = TRUE)
  )

biaoRice <- left_join(biaoRice, KFriceRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoWheat <- left_join(biaoWheat, KFwheatRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoMaize <- left_join(biaoMaize, KFmaizeRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))
biaoSoybean <- left_join(biaoSoybean, KFsoybeanRegion %>% dplyr::select(Region, mean), by = c("subregion" = "Region"))


biaoRice$Krate[is.na(biaoRice$Krate)] <- biaoRice$mean[is.na(biaoRice$Krate)]
biaoWheat$Krate[is.na(biaoWheat$Krate)] <- biaoWheat$mean[is.na(biaoWheat$Krate)]
biaoMaize$Krate[is.na(biaoMaize$Krate)] <- biaoMaize$mean[is.na(biaoMaize$Krate)]
biaoSoybean$Krate[is.na(biaoSoybean$Krate)] <- biaoSoybean$mean[is.na(biaoSoybean$Krate)]


sum(is.na(biaoRice$Krate))
sum(is.na(biaoWheat$Krate))
sum(is.na(biaoMaize$Krate))
sum(is.na(biaoSoybean$Krate))



biaoRice$Krate[is.na(biaoRice$Krate)] <- mean(KFrice$Krate,na.rm=TRUE)
biaoWheat$Krate[is.na(biaoWheat$Krate)] <- mean(KFwheat$Krate,na.rm=TRUE)
biaoMaize$Krate[is.na(biaoMaize$Krate)] <- mean(KFmaize$Krate,na.rm=TRUE)
biaoSoybean$Krate[is.na(biaoSoybean$Krate)] <- mean(KFsoybean$Krate,na.rm=TRUE)

biaoRice$mean <- NULL
biaoWheat$mean <- NULL
biaoMaize$mean <- NULL
biaoSoybean$mean <- NULL



```

####Tillage Extraction
#####Fill
```{r}


raster_data <- rast("maizetill.tif")
window_matrix <- matrix(1, nrow=11, ncol=11)
filled_raster <- focal(
  raster_data,
  w = window_matrix, 
  fun = "modal",
  na.policy = "only",  
  na.rm = TRUE,
  pad = FALSE           
)


max_iter <- 5
for (i in 1:max_iter) {
  filled_raster <- focal(
    filled_raster,
    w = window_matrix,  
    fun = "modal",
    na.policy = "only",
    na.rm = TRUE
  )
  if (!any(is.na(values(filled_raster)))) break
}
writeRaster(filled_raster,"
            maizetill.tif")


plot(filled_raster, col = hcl.colors(100, "Blues"))
plot(raster_data, col = hcl.colors(100, "Blues"))

raster_data <- rast("soybeantill.tif")
window_matrix <- matrix(1, nrow=11, ncol=11)
filled_raster <- focal(
  raster_data,
  w = window_matrix, 
  fun = "modal",
  na.policy = "only",  
  na.rm = TRUE,
  pad = FALSE           
)


max_iter <- 5
for (i in 1:max_iter) {
  filled_raster <- focal(
    filled_raster,
    w = window_matrix,  
    fun = "modal",
    na.policy = "only",
    na.rm = TRUE
  )
  if (!any(is.na(values(filled_raster)))) break
}
writeRaster(filled_raster,"soybeantill.tif")


```
##### Extraction
```{r}

names(biaoMaize)
new_points_sp <- vect(biaoMaize, geom = c("x", "y"), crs = "EPSG:4326", keepgeom =TRUE)

folder_path <- "/"
tif_files <- list.files(path = folder_path, pattern = "\\.tif$", full.names = TRUE)
extracted_values_list <- list()

mode_na_rm <- function(x) {
  x <- x[!is.na(x)]  
  if (length(x) == 0) return(NA)  
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}


initial_buffer <- 1000
buffer_multipliers <- c(10, 100, 1000, 10000)

for (tif_file in tif_files) {
  start_time <- Sys.time()  
  raster_data <- rast(tif_file)
  extracted_values <- terra::extract(raster_data, new_points_sp)
  for (multiplier in buffer_multipliers) {
    na_index <- is.na(extracted_values[, 2]) 
    
    if (any(na_index)) {
      
      buffered_points <- buffer(new_points_sp[na_index, ], width = initial_buffer * multiplier)
      buffered_extracted_values <- terra::extract(raster_data, buffered_points, fun = mode_na_rm)
      extracted_values[na_index, 2] <- buffered_extracted_values[, 2] 
    } else {
      break  
    }
  }
  
  column_name <- gsub("\\.tif$", "", basename(tif_file))  
  new_points_sp[[column_name]] <- extracted_values[, 2]
  end_time <- Sys.time()  
  
  
  cat("File:", tif_file, "\n")
  cat("Start time:", start_time, "\n")
  cat("End time:", end_time, "\n")
  cat("Duration:", difftime(end_time, start_time, units = "secs"), "seconds\n\n")
}


biaoMaize <-  as.data.frame(new_points_sp)  





new_points_sp <- vect(biaoSoybean, geom = c("x", "y"), crs = "EPSG:4326", keepgeom =TRUE)

folder_path <- "/"
tif_files <- list.files(path = folder_path, pattern = "\\.tif$", full.names = TRUE)
extracted_values_list <- list()




initial_buffer <- 1000
buffer_multipliers <- c(10, 100, 1000, 10000)

for (tif_file in tif_files) {
  start_time <- Sys.time()  
  raster_data <- rast(tif_file)
  extracted_values <- terra::extract(raster_data, new_points_sp)
  for (multiplier in buffer_multipliers) {
    na_index <- is.na(extracted_values[, 2]) 
    
    if (any(na_index)) {
      
      buffered_points <- buffer(new_points_sp[na_index, ], width = initial_buffer * multiplier)
      buffered_extracted_values <- terra::extract(raster_data, buffered_points, fun = mode_na_rm)
      extracted_values[na_index, 2] <- buffered_extracted_values[, 2] 
    } else {
      break  
    }
  }
  
  column_name <- gsub("\\.tif$", "", basename(tif_file))  
  new_points_sp[[column_name]] <- extracted_values[, 2]
  end_time <- Sys.time()  
  
  
  cat("File:", tif_file, "\n")
  cat("Start time:", start_time, "\n")
  cat("End time:", end_time, "\n")
  cat("Duration:", difftime(end_time, start_time, units = "secs"), "seconds\n\n")
}

biaoSoybean <-  as.data.frame(new_points_sp)  

names(biaoMaize)
names(biaoSoybean)

biaoMaize$maizetill[biaoMaize$maizetill %in% c(1, 2)] <- 1
biaoMaize$maizetill[biaoMaize$maizetill > 2] <- 0

biaoSoybean$soybeantill[biaoSoybean$soybeantill %in% c(1, 2)] <- 1
biaoSoybean$soybeantill[biaoSoybean$soybeantill > 2] <- 0

```
###Rename Columns
```{r}
names(biaoRice)
zero_rows <- biaoRice[biaoRice$Nrate == 0 | biaoRice$Prate == 0 , ]
zero_rows <- biaoWheat[biaoWheat$Nrate == 0 | biaoWheat$Prate == 0 , ]
zero_rows <- biaoMaize[biaoMaize$Nrate == 0 | biaoMaize$Prate == 0 , ]
zero_rows <- biaoSoybean[(!is.na(biaoSoybean$Nrate) & biaoSoybean$Nrate == 0) | 
                           (!is.na(biaoSoybean$Prate) & biaoSoybean$Prate == 0), ]
biaoSoybean$Nrate[biaoSoybean$Nrate == 0] <- NA
biaoSoybean$Prate[biaoSoybean$Prate == 0] <- NA

names(biaoRice)
biaoRice <- biaoRice %>%
  rename(
    "MAT"   = "X2000_2022MAT",
    "MAP"   = "X2000_2022MAP",
    "ET"    = "ET23",
    "AI"    = "X2000_2022AI",
    "Sand"  = "SAND30",
    "Silt"  = "SILT30",
    "Clay"  = "CLAY30",
    "BD"    = "BD30",
    "pH"    = "pH30",
    "TN"    = "TN30",
    "Input.N" = "Nrate",
    "Input.P" = "Prate",
    "Input.K" = "Krate",
    "GDPPC"   = "gdp_mean",
    "PD"      = "Population_mean",
    "UR"      = "Urbanization_mean",
    "MYS"     = "Education_mean"
  )
biaoRice$During <- 1
biaoRice$FAT <- "Inorganic"


names(biaoWheat)
biaoWheat <- biaoWheat %>%
  rename(
    "MAT"   = "X2000_2022MAT",
    "MAP"   = "X2000_2022MAP",
    "ET"    = "ET23",
    "AI"    = "X2000_2022AI",
    "Sand"  = "SAND30",
    "Silt"  = "SILT30",
    "Clay"  = "CLAY30",
    "BD"    = "BD30",
    "pH"    = "pH30",
    "TN"    = "TN30",
    "Input.N" = "Nrate",
    "Input.P" = "Prate",
    "Input.K" = "Krate",
    "GDPPC"   = "gdp_mean",
    "PD"      = "Population_mean",
    "UR"      = "Urbanization_mean",
    "MYS"     = "Education_mean"
  )
biaoWheat$During <- 1
biaoWheat$FAT <- "Inorganic"


names(biaoMaize)
biaoMaize <- biaoMaize %>%
  rename(
    "MAT"   = "X2000_2022MAT",
    "MAP"   = "X2000_2022MAP",
    "ET"    = "ET23",
    "AI"    = "X2000_2022AI",
    "Sand"  = "SAND30",
    "Silt"  = "SILT30",
    "Clay"  = "CLAY30",
    "BD"    = "BD30",
    "pH"    = "pH30",
    "TN"    = "TN30",
    "Input.N" = "Nrate",
    "Input.P" = "Prate",
    "Input.K" = "Krate",
    "GDPPC"   = "gdp_mean",
    "PD"      = "Population_mean",
    "UR"      = "Urbanization_mean",
    "MYS"     = "Education_mean",
    "Tillage"      = "maizetill"
  )
biaoMaize$During <- 1
biaoMaize$FAT <- "Inorganic"



names(biaoSoybean)
biaoSoybean <- biaoSoybean %>%
  rename(
    "MAT"   = "X2000_2022MAT",
    "MAP"   = "X2000_2022MAP",
    "ET"    = "ET23",
    "AI"    = "X2000_2022AI",
    "Sand"  = "SAND30",
    "Silt"  = "SILT30",
    "Clay"  = "CLAY30",
    "BD"    = "BD30",
    "pH"    = "pH30",
    "TN"    = "TN30",
    "Input.N" = "Nrate",
    "Input.P" = "Prate",
    "Input.K" = "Krate",
    "GDPPC"   = "gdp_mean",
    "PD"      = "Population_mean",
    "UR"      = "Urbanization_mean",
    "MYS"     = "Education_mean",
    "Tillage"  = "soybeantill"
  )
biaoSoybean$During <- 1
biaoSoybean$FAT <- "Inorganic"

save(biaoRice, 
     biaoWheat, 
     biaoMaize, 
     biaoSoybean, 
     file = "数据准备.RData")



combined_list <- list(
  biaoRice = biaoRice,
  biaoWheat = biaoWheat,
  biaoMaize = biaoMaize,
  biaoSoybean = biaoSoybean
)

saveRDS(combined_list, file = "数据准备备份.rds")


```
###prediction
```{r}
load("数据准备.RData")
load("random_forest_models.RData")


biaoRice$FAT <- as.factor(biaoRice$FAT)
biaoWheat$FAT <- as.factor(biaoWheat$FAT)

biaoMaize$Tillage <- as.factor(biaoMaize$Tillage)
biaoMaize$FAT <- as.factor(biaoMaize$FAT)

biaoSoybean$Tillage <- as.factor(biaoSoybean$Tillage)
biaoSoybean$FAT <- as.factor(biaoSoybean$FAT)



predicted=predict(rf_results1,biaoRice)
v <- predict(rf_results1, biaoRice, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoRice$predictedNUE2010<- predicted
biaoRice$SDN2010 <- SD


predicted=predict(rf_results2,biaoRice)
v <- predict(rf_results2, biaoRice, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoRice$predictedPUE2010 <- predicted
biaoRice$SDP2010 <- SD



biaoWheat$FAT <- factor(
  biaoWheat$FAT, 
  levels = levels(biao$FAT)  
)
names(biaoWheat)
str(biaoWheat)
predicted=predict(rf_results3,biaoWheat)
v <- predict(rf_results3, biaoWheat, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoWheat$predictedNUE2010<- predicted
biaoWheat$SDN2010 <- SD

predicted=predict(rf_results4,biaoWheat)
v <- predict(rf_results4, biaoWheat, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoWheat$predictedPUE2010 <- predicted
biaoWheat$SDP2010 <- SD


biaoMaize$FAT <- factor(
  biaoMaize$FAT, 
  levels = levels(biao$FAT)  
)
biaoMaize$Tillage <- factor(
  biaoMaize$Tillage, 
  levels = levels(biao$Tillage)  
)

predicted=predict(rf_results5,biaoMaize)
v <- predict(rf_results5, biaoMaize, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoMaize$predictedNUE2010<- predicted
biaoMaize$SDN2010 <- SD

rf_results6$rf
predicted=predict(rf_results6,biaoMaize)
v <- predict(rf_results6, biaoMaize, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoMaize$predictedPUE2010 <- predicted
biaoMaize$SDP2010 <- SD



biaoSoybean$FAT <- factor(
  biaoSoybean$FAT, 
  levels = levels(biao$FAT)  
)
biaoSoybean$Tillage <- factor(
  biaoSoybean$Tillage, 
  levels = levels(biao$Tillage)  
)

predicted=predict(rf_results7,biaoSoybean)
v <- predict(rf_results7, biaoSoybean, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoSoybean$predictedNUE2010<- predicted
biaoSoybean$SDN2010 <- SD

predicted=predict(rf_results8,biaoSoybean)
v <- predict(rf_results8, biaoSoybean, predict.all=TRUE)
SD=apply(v$individual,1,sd)
biaoSoybean$predictedPUE2010 <- predicted
biaoSoybean$SDP2010 <- SD

save(biaoRice, 
     biaoWheat, 
     biaoMaize, 
     biaoSoybean, 
     file = "预测结果准备校准.RData")

```

