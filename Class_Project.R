#-------------------------------------------------------------------------------
# Class Project -- Sky Nelson
#-------------------------------------------------------------------------------
# First step, read in our CSV file

housing <- read.csv("./housing.csv")

# Cast ocean_proximity as a factor class (from its current character class)
housing$ocean_proximity <- as.factor(housing$ocean_proximity)

class(housing)
#[1] "data.frame"

class(housing$ocean_proximity)
#[1] "factor"

levels(housing$ocean_proximity)
#[1] "<1H OCEAN"  "INLAND"     "ISLAND"     "NEAR BAY"   "NEAR OCEAN"

#-------------------------------------------------------------------------------
# EDA and Data Viz
#-------------------------------------------------------------------------------

# Run head and tail 
head(housing)
# longitude  latitude housing_median_age total_rooms total_bedrooms population households
#1   -122.23    37.88                 41         880            129        322        126
#2   -122.22    37.86                 21        7099           1106       2401       1138
#3   -122.24    37.85                 52        1467            190        496        177
#4   -122.25    37.85                 52        1274            235        558        219
#5   -122.25    37.85                 52        1627            280        565        259
#6   -122.25    37.85                 52         919            213        413        193
#median_income median_house_value ocean_proximity
#1        8.3252             452600        NEAR BAY
#2        8.3014             358500        NEAR BAY
#3        7.2574             352100        NEAR BAY
#4        5.6431             341300        NEAR BAY
#5        3.8462             342200        NEAR BAY
#6        4.0368             269700        NEAR BAY

tail(housing)
#      longitude latitude housing_median_age total_rooms total_bedrooms population
#20635   -121.56    39.27                 28        2332            395       1041
#20636   -121.09    39.48                 25        1665            374        845
#20637   -121.21    39.49                 18         697            150        356
#20638   -121.22    39.43                 17        2254            485       1007
#20639   -121.32    39.43                 18        1860            409        741
#20640   -121.24    39.37                 16        2785            616       1387
#      households median_income median_house_value ocean_proximity
#20635        344        3.7125             116800          INLAND
#20636        330        1.5603              78100          INLAND
#20637        114        2.5568              77100          INLAND
#20638        433        1.7000              92300          INLAND
#20639        349        1.8672              84700          INLAND
#20640        530        2.3886              89400          INLAND

# Run summary function
summary(housing)
#.    longitude         latitude     housing_median_age  total_rooms    total_bedrooms  
#Min.   :-124.3   Min.   :32.54   Min.   : 1.00      Min.   :    2   Min.   :   1.0  
#1st Qu.:-121.8   1st Qu.:33.93   1st Qu.:18.00      1st Qu.: 1448   1st Qu.: 296.0  
#Median :-118.5   Median :34.26   Median :29.00      Median : 2127   Median : 435.0  
#Mean   :-119.6   Mean   :35.63   Mean   :28.64      Mean   : 2636   Mean   : 537.9  
#3rd Qu.:-118.0   3rd Qu.:37.71   3rd Qu.:37.00      3rd Qu.: 3148   3rd Qu.: 647.0  
#Max.   :-114.3   Max.   :41.95   Max.   :52.00      Max.   :39320   Max.   :6445.0  
#                                                    NA's   :207     
#   population      households     median_income     median_house_value   ocean_proximity
#Min.   :    3   Min.   :   1.0   Min.   : 0.4999   Min.   : 14999     <1H OCEAN :9136  
#1st Qu.:  787   1st Qu.: 280.0   1st Qu.: 2.5634   1st Qu.:119600     INLAND    :6551  
#Median : 1166   Median : 409.0   Median : 3.5348   Median :179700     ISLAND    :   5  
#Mean   : 1425   Mean   : 499.5   Mean   : 3.8707   Mean   :206856     NEAR BAY  :2290  
#3rd Qu.: 1725   3rd Qu.: 605.0   3rd Qu.: 4.7432   3rd Qu.:264725     NEAR OCEAN:2658  
#Max.   :35682   Max.   :6082.0   Max.   :15.0001   Max.   :500001 

# Calculate a correlation matrix of housing (only numeric )
cor(housing[,1:9], use = "complete.obs")
#                     longitude    latitude housing_median_age total_rooms total_bedrooms   population  households median_income median_house_value
#longitude           1.00000000 -0.92461611        -0.10935655  0.04548017     0.06960802  0.100270301  0.05651277  -0.015550150        -0.04539822
#latitude           -0.92461611  1.00000000         0.01189907 -0.03666681    -0.06698283 -0.108997344 -0.07177419  -0.079626319        -0.14463821
#housing_median_age -0.10935655  0.01189907         1.00000000 -0.36062830    -0.32045104 -0.295787297 -0.30276797  -0.118277723         0.10643205
#total_rooms         0.04548017 -0.03666681        -0.36062830  1.00000000     0.93037950  0.857281251  0.91899153   0.197881519         0.13329413
#total_bedrooms      0.06960802 -0.06698283        -0.32045104  0.93037950     1.00000000  0.877746743  0.97972827  -0.007722850         0.04968618
#population          0.10027030 -0.10899734        -0.29578730  0.85728125     0.87774674  1.000000000  0.90718590   0.005086624        -0.02529973
#households          0.05651277 -0.07177419        -0.30276797  0.91899153     0.97972827  0.907185900  1.00000000   0.013433892         0.06489355
#median_income      -0.01555015 -0.07962632        -0.11827772  0.19788152    -0.00772285  0.005086624  0.01343389   1.000000000         0.68835548
#median_house_value -0.04539822 -0.14463821         0.10643205  0.13329413     0.04968618 -0.025299732  0.06489355   0.688355475         1.00000000

# I am actually going to include a correlation plot to visualize 
# the above matrix much more easily (from MODULE 7)
library(corrplot)
par(xpd=TRUE)  
corrplot(cor(na.omit(housing[,1:9])), 
         method="ellipse", 
         type="upper",
         cl.pos="n",
         tl.pos="diag",
         mar = c(4, 0, 4, 0))
corrplot(cor(na.omit(housing[,1:9])),
         method="number",
         type="lower",
         tl.pos="n",
         cl.pos="n",
         add=TRUE)

# Create histograms for each numeric variable
for (i in colnames(housing)) {
  if (class(housing[[i]]) == "numeric") {
    hist(housing[[i]], 
         main = c("Histogram of", i), 
         xlab = i)
  }
}

# Create boxplots for each numeric variable
for (i in colnames(housing)) {
  if (class(housing[[i]]) == "numeric") {
    boxplot(housing[[i]], 
            main = c("Boxplot of", i), 
            ylab = i)
  }
}

# Create boxplots for housing_median_age, median_income, and median_house_value 
# variables with respect to "ocean_proximity"
for (i in colnames(housing)) {
  if (i %in% c("housing_median_age", "median_income", "median_house_value")) {
    boxplot(housing[[i]] ~ housing$ocean_proximity, 
            main = c("Boxplot of", i), 
            ylab = i, 
            xlab = "Ocean Proximity")
  }
}
#-------------------------------------------------------------------------------
# Data Transformation
#-------------------------------------------------------------------------------
# Impute statistical median to convert NA values in our numeric columns (impute
# only takes matrices not vectors, )
library(e1071)
housing[,1:9] <- impute(housing[,1:9], 
                        what = "median")
summary(housing)
# longitude         latitude     housing_median_age  total_rooms    total_bedrooms     population      households     median_income     median_house_value   ocean_proximity
#Min.   :-124.3   Min.   :32.54   Min.   : 1.00      Min.   :    2   Min.   :   1.0   Min.   :    3   Min.   :   1.0   Min.   : 0.4999   Min.   : 14999     <1H OCEAN :9136  
#1st Qu.:-121.8   1st Qu.:33.93   1st Qu.:18.00      1st Qu.: 1448   1st Qu.: 297.0   1st Qu.:  787   1st Qu.: 280.0   1st Qu.: 2.5634   1st Qu.:119600     INLAND    :6551  
#Median :-118.5   Median :34.26   Median :29.00      Median : 2127   Median : 435.0   Median : 1166   Median : 409.0   Median : 3.5348   Median :179700     ISLAND    :   5  
#Mean   :-119.6   Mean   :35.63   Mean   :28.64      Mean   : 2636   Mean   : 536.8   Mean   : 1425   Mean   : 499.5   Mean   : 3.8707   Mean   :206856     NEAR BAY  :2290  
#3rd Qu.:-118.0   3rd Qu.:37.71   3rd Qu.:37.00      3rd Qu.: 3148   3rd Qu.: 643.2   3rd Qu.: 1725   3rd Qu.: 605.0   3rd Qu.: 4.7432   3rd Qu.:264725     NEAR OCEAN:2658  
#Max.   :-114.3   Max.   :41.95   Max.   :52.00      Max.   :39320   Max.   :6445.0   Max.   :35682   Max.   :6082.0   Max.   :15.0001   Max.   :500001                      

# No more NA/NaN values!

# Let's one-hot encode ocean proximity for better use in machine learning (use model.matrix)
# Copy of housing for machine learning
mlhousing <- housing
prox_mat <- model.matrix(~ ocean_proximity - 1, 
                         data = housing)
colnames(prox_mat) <- sub("ocean_proximity", "", 
                          colnames(prox_mat))
mlhousing <- cbind(mlhousing, prox_mat)
# Remove ocean_proximity variable
mlhousing$ocean_proximity <- NULL
head(mlhousing)
#  longitude latitude housing_median_age total_rooms total_bedrooms population households median_income median_house_value <1H OCEAN INLAND ISLAND NEAR BAY NEAR OCEAN
#1   -122.23    37.88                 41         880            129        322        126        8.3252             452600         0      0      0        1          0
#2   -122.22    37.86                 21        7099           1106       2401       1138        8.3014             358500         0      0      0        1          0
#3   -122.24    37.85                 52        1467            190        496        177        7.2574             352100         0      0      0        1          0
#4   -122.25    37.85                 52        1274            235        558        219        5.6431             341300         0      0      0        1          0
#5   -122.25    37.85                 52        1627            280        565        259        3.8462             342200         0      0      0        1          0
#6   -122.25    37.85                 52         919            213        413        193        4.0368             269700         0      0      0        1          0

# Create new variables mean_bedroom and mean_room (total_bedrooms/households, total_rooms/households respectively)
library(dplyr)
# Use mutate to create new columns 
mlhousing <- mlhousing |>
  mutate(mean_bedrooms = total_bedrooms/households,
         mean_rooms = total_rooms/households) |>
  relocate(mean_rooms, .after = housing_median_age) |>
  relocate(mean_bedrooms, .after = mean_rooms)
# Remove unnecessary columns
mlhousing$total_bedrooms <- NULL
mlhousing$total_rooms <- NULL

summary(mlhousing)
#  longitude         latitude     housing_median_age   mean_rooms       mean_bedrooms       population      households     median_income     median_house_value   <1H OCEAN          INLAND           ISLAND             NEAR BAY        NEAR OCEAN    
#Min.   :-124.3   Min.   :32.54   Min.   : 1.00      Min.   :  0.8462   Min.   : 0.1212   Min.   :    3   Min.   :   1.0   Min.   : 0.4999   Min.   : 14999     Min.   :0.0000   Min.   :0.0000   Min.   :0.0000000   Min.   :0.0000   Min.   :0.0000  
#1st Qu.:-121.8   1st Qu.:33.93   1st Qu.:18.00      1st Qu.:  4.4407   1st Qu.: 1.0055   1st Qu.:  787   1st Qu.: 280.0   1st Qu.: 2.5634   1st Qu.:119600     1st Qu.:0.0000   1st Qu.:0.0000   1st Qu.:0.0000000   1st Qu.:0.0000   1st Qu.:0.0000  
#Median :-118.5   Median :34.26   Median :29.00      Median :  5.2291   Median : 1.0489   Median : 1166   Median : 409.0   Median : 3.5348   Median :179700     Median :0.0000   Median :0.0000   Median :0.0000000   Median :0.0000   Median :0.0000  
#Mean   :-119.6   Mean   :35.63   Mean   :28.64      Mean   :  5.4290   Mean   : 1.1009   Mean   : 1425   Mean   : 499.5   Mean   : 3.8707   Mean   :206856     Mean   :0.4426   Mean   :0.3174   Mean   :0.0002423   Mean   :0.1109   Mean   :0.1288  
#3rd Qu.:-118.0   3rd Qu.:37.71   3rd Qu.:37.00      3rd Qu.:  6.0524   3rd Qu.: 1.1000   3rd Qu.: 1725   3rd Qu.: 605.0   3rd Qu.: 4.7432   3rd Qu.:264725     3rd Qu.:1.0000   3rd Qu.:1.0000   3rd Qu.:0.0000000   3rd Qu.:0.0000   3rd Qu.:0.0000  
#Max.   :-114.3   Max.   :41.95   Max.   :52.00      Max.   :141.9091   Max.   :34.0667   Max.   :35682   Max.   :6082.0   Max.   :15.0001   Max.   :500001     Max.   :1.0000   Max.   :1.0000   Max.   :1.0000000   Max.   :1.0000   Max.   :1.0000  

# Scale our data using R's built-in scale function (z-score)
cleaned_housing <- as.data.frame(scale(mlhousing[1:8]))
# Combine the non-scaled (response and one-hot encoded variables)
cleaned_housing <- cbind.data.frame(cleaned_housing, mlhousing[,9:14])
# Take a look at our result!
head(cleaned_housing)
#  longitude latitude housing_median_age mean_rooms mean_bedrooms population households median_income median_house_value <1H OCEAN INLAND ISLAND NEAR BAY NEAR OCEAN
#1 -1.327803 1.052523          0.9821189  0.6285442  -0.148510661 -0.9744050 -0.9770092    2.34470896             452600         0      0      0        1          0
#2 -1.322812 1.043159         -0.6070042  0.3270334  -0.248535936  0.8614180  1.6699206    2.33218146             358500         0      0      0        1          0
#3 -1.332794 1.038478          1.8561366  1.1555925  -0.052900657 -0.8207575 -0.8436165    1.78265622             352100         0      0      0        1          0
#4 -1.337785 1.038478          1.8561366  0.1569623  -0.053646030 -0.7660095 -0.7337637    0.93294491             341300         0      0      0        1          0
#5 -1.337785 1.038478          1.8561366  0.3447024  -0.038194658 -0.7598283 -0.6291419   -0.01288068             342200         0      0      0        1          0
#6 -1.337785 1.038478          1.8561366 -0.2697231   0.005232996 -0.8940491 -0.8017678    0.08744452             269700         0      0      0        1          0

# Create train and test sets
# Set seed for reproducibility
set.seed(123)

# Create sample size of 70% for train set using caret 
#install.packages("caret")
library(caret)
train_indices <- createDataPartition(cleaned_housing$median_house_value, 
                                     p = 0.7, 
                                     list = FALSE) 
train_data <- cleaned_housing[train_indices, ]
test_data <- cleaned_housing[-train_indices, ]

# We're ready to use randomForest
#install.packages("randomForest")
library(randomForest)
# Create two sets for train, train_x that has everything BUT the reponse variable,
# and train_y, that is a numeric vector of the response variable (and nothing else)
train_x <- train_data[ , setdiff(names(train_data), "median_house_value")]
train_y <- train_data[ , "median_house_value"]

rf <- randomForest(x=train_x, y = train_y,
                   ntree = 500, importance = TRUE)
names(rf)
#[1] "call"            "type"            "predicted"       "mse"             "rsq"             "oob.times"       "importance"     
#[8] "importanceSD"    "localImportance" "proximity"       "ntree"           "mtry"            "forest"          "coefs"          
#[15] "y"               "test"            "inbag"  

# Calculate the RMSE using MSE
# Get the "last" MSE
last_mse <- rf$mse[length(rf$mse)]
last_mse
#[1] 2452591868
# Take the square root
rmse <- sqrt(last_mse)
rmse
#[1] 49523.65

# Evaluate our model!
# Create test_x and test_y (same logic as above)
test_x <- test_data[,setdiff(names(test_data), "median_house_value")]
test_y <- test_data[,"median_house_value"]
predictions <- predict(rf, test_x)
squared_errors <- (predictions - test_y)^2
test_mse <- mean(squared_errors)
test_rmse <- sqrt(test_mse)
test_rmse
#[1] 49250.33

# Create a Variable Importance Plot
varImpPlot(rf)

# Use the importance() function
importance(rf)
#                    %IncMSE IncNodePurity
#longitude          63.027702  2.219632e+13
#latitude           59.076339  1.957994e+13
#housing_median_age 83.070970  8.982554e+12
#mean_rooms         50.968823  1.825116e+13
#mean_bedrooms      44.616060  6.645494e+12
#population         39.723426  6.502539e+12
#households         41.736546  7.031440e+12
#median_income      93.035165  6.314200e+13
#<1H OCEAN          21.185509  3.726125e+12
#INLAND             48.154748  2.648357e+13
#ISLAND              3.355514  3.254010e+10
#NEAR BAY           13.221076  1.064066e+12
#NEAR OCEAN         17.374070  1.925199e+12

# It looks like the most important feature variable (by both percent increase 
# mean square error and increase in node purity) is median_income. 
# Other important variables: longitude and latitude, mean_rooms, housing_median_age


# Let's re-train using feature variables with a %IncMSE score >50
streamlined_housing <- cleaned_housing[,c("longitude", 
                                          "latitude", 
                                          "mean_rooms", 
                                          "housing_median_age", 
                                          "median_income", 
                                          "median_house_value")]

head(streamlined_housing, 1)
#  longitude latitude mean_rooms housing_median_age median_income median_house_value
#1 -1.327803 1.052523  0.6285442          0.9821189      2.344709             452600

# Create Data Partition for Train/Test
set.seed(123)
train_indices <- createDataPartition(cleaned_housing$median_house_value, 
                                     p = 0.7, 
                                     list = FALSE) 
train_data <- streamlined_housing[train_indices, ]
test_data <- streamlined_housing[-train_indices, ]

# Create two sets for train, train_x
train_x <- train_data[ , setdiff(names(train_data), "median_house_value")]
train_y <- train_data[,"median_house_value"]
# Run the randomForest using our streamlined data
rf <- randomForest(x=train_x, y = train_y,
                   ntree = 500, importance = TRUE)
# Get the "last" MSE
last_mse <- rf$mse[length(rf$mse)]
last_mse
#[1] 2820857984
# Take the square root
rmse <- sqrt(last_mse)
rmse
#[1] 53111.75

# We achieved a smaller RMSE with our full set of feature variables than without
#-------------------------------------------------------------------------------
# Polished visuals
# Histograms
ggplot(housing, aes(median_house_value)) +
  geom_histogram(bins = 11, color = "white", fill = "#56B4E9") +
  labs(x = "Median House Value (USD)", y = "Count",
       title = "Histogram of Median House Value")

p1 <- ggplot(housing, aes(housing_median_age)) +
  geom_histogram(bins = 11, color = "white", fill = "#56B4E9") +
  labs(x = "Median House Age (years)", y = "Count",
       title = "Histogram of Housing Median Age")
p2 <- ggplot(housing, aes(total_rooms)) +
  geom_histogram(bins = 16, color = "white", fill = "#56B4E9") +
  labs(x = "Total Rooms", y = "Count",
       title = "Histogram of Total Rooms")
p3 <- ggplot(housing, aes(total_bedrooms)) +
  geom_histogram(bins = 16, color = "white", fill = "#56B4E9") +
  labs(x = "Total Bedrooms", y = "Count",
       title = "Histogram of Total Bedrooms")
p4 <- ggplot(housing, aes(population)) +
  geom_histogram(bins = 16, color = "white", fill = "#56B4E9") +
  labs(x = "Population", y = "Count",
       title = "Histogram of Population")
p5 <- ggplot(housing, aes(households)) +
  geom_histogram(bins = 16, color = "white", fill = "#56B4E9") +
  labs(x = "Households", y = "Count",
       title = "Histogram of Households")
p6 <- ggplot(housing, aes(median_income)) +
  geom_histogram(bins = 11, color = "white", fill = "#56B4E9") +
  labs(x = "Median Income (Scaled)", y = "Count",
       title = "Histogram of Median Income")
library(gridExtra)
grid.arrange(p1, p2, p3, p4, p5, p6, nrow = 3)

# Boxplots
b1<-ggplot(housing, aes(x = ocean_proximity, y = median_house_value, fill = ocean_proximity)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 1) +
  labs(
    title = "Median House Value by Ocean Proximity",
    x = "Ocean Proximity",
    y = "Median House Value (USD)"
  )
b2<-ggplot(housing, aes(x = ocean_proximity, y = housing_median_age, fill = ocean_proximity)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 1) +
  labs(
    title = "Median House Age by Ocean Proximity",
    x = "Ocean Proximity",
    y = "Median House Age (Years)"
  )
b3<-ggplot(housing, aes(x = ocean_proximity, y = median_income, fill = ocean_proximity)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 1) +
  labs(
    title = "Median Income by Ocean Proximity",
    x = "Ocean Proximity",
    y = "Median Income (Scaled)"
  )
grid.arrange(b1, b2, b3, nrow = 3)

# A geeographic heatmap (not included in the final report, but an interesting experiment)
ggplot(housing, aes(x = longitude, y = latitude, fill = median_house_value)) +
     geom_tile() +
     coord_fixed() +
     scale_fill_gradient(low = "blue", high = "red") +
     labs(title = "Geographic Heatmap")
