########################################################################
############ Land cover classification project #########################
########################################################
rm(list = ls())
#Load my data
library(terra)
band2 <- rast("T26PQB_20230501T121659_B02_10m.jp2")
band3 <- rast("T26PQB_20230501T121659_B03_10m.jp2")
band4 <- rast("T26PQB_20230501T121659_B04_10m.jp2")
band8 <- rast("T26PQB_20230501T121659_B08_10m.jp2")
sent2 <- c(band2, band3, band4, band8)
plot(sent2)

sent2 <- crop(x=sent2, y= c(765000, 795000, 1638000, 1667000))
plot(sent2)
### (NIR-Red)/(NIR+Red)
ndvi <- (band8-band4)/(band8+band4)
plot(ndvi)
ndvi1 <- crop(x=ndvi, y= c(765000, 795000, 1638000, 1667000))
plot(ndvi1)
##result should be a image with 5 bands
result <- c(sent2, ndvi1)
plot(result)
names(result) <- c("B02", "B03", "B04", "B08", "ndvi1")
plot(result)
##Export my file 
writeRaster(result, "fogo_sent2_ndvi.tif", overwrite= TRUE, datatype= "FLT4S")
### load my croped dara
sentinel <- rast("fogo_sent2_ndvi.tif")
print(sentinel)
library(sf)
polygon <- st_read("pol.gpkg")
st_crs(polygon) <- 32626
polygon$ID <- seq(1:nrow(polygon))
plot(polygon)
reference_data <- extract(sentinel, polygon)
reference_data <- merge(reference_data, polygon, by= "ID")
names(reference_data)
library(randomForest)
rfmodel <- randomForest(x=reference_data[,c("B02", "B03", "B04", "B08","ndvi1")],
                        y=as.factor(reference_data[,c("hgt")]), ntree= 100)
rfmodel
plot(sentinel)
lcc <- predict(sentinel, rfmodel)
plot(lcc)
###Secpnd day #

test_sample <- sample(nrow(reference_data), nrow(reference_data)/4)
test_set <- reference_data[test_sample,]
train_set <- reference_data[-test_sample,]

##model
rfmodel1 <- randomForest(x=train_set[,c("B02", "B03", "B04", "B08","ndvi1")],
                        y=as.factor(train_set[,c("hgt")]), ntree= 100)
rfmodel1
test_set$prediction <- predict(rfmodel1, test_set)
cfm <- table(test_set$hgt, test_set$prediction)
sum(diag(cfm))/sum(cfm)
#########
library(caret)
caret::confusionMatrix(as.factor(test_set$hgt), as.factor(test_set$prediction))
#Train a random forest model with the caret framework
#do a 5-cossvalidation:
# split the data set into 5 groups, then train 5 models, each with one group left out
#for model accuracy assesment
mlmodel <- train(x=train_set[,c("B02", "B03", "B04", "B08","ndvi1")], y= train_set[,"hgt"],
                 method="rf", ntree=100,
               trControl = trainControl(method = "cv", number = 5),
              tuneLength = 1 )
mlmodel
#Setup of spatial cross validation###
library(CAST)
spatialfolds <- CreateSpacetimeFolds(x=train_set, spacevar = "ID",
                                      class = "hgt",
                                      k=5)

mlmodel_scv <- train(x=train_set[,c("B02", "B03", "B04", "B08","ndvi1")], y= train_set[,"hgt"],
                  method="rf", ntree=100,
                  trControl = trainControl(method = "cv", 
                                           index = spatialfolds$index,
                                           indexOut = spatialfolds$indexOut,
                                           number = 8),
                  tuneLength = 1 )
mlmodel_scv
#END
