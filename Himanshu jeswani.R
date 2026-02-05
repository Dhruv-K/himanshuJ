#Installing wooldridge package

install.packages("wooldridge")
#initialising wooldridge package 
library(wooldridge)
data()
#opening Hprice1 Dataset
hprice1
x <- hprice1
#details about the dataset
head(x)
#opening ggplot packages 
library(ggplot2)
summary(x)
str(x)
#calculating the correlation between the data
corr_data <- cor(x)
print(corr_data)
#descriptive statistics of the data
summary(x$price)
summary(x$sqrft)
summary(x$bdrms)
summary(x$colonial)

#histogram of the descriptive statistics of data
hist(x$price,main="Price",xlab="price")
hist(x$sqrft,main="Square ft",xlab="square ft")
barplot(x$bdrms,main="No. of Bedrooms",xlab="bedrooms")
#plotting histogram relating the price of houses
ggplot(hprice1,aes(x=price)) + geom_histogram(binwidth = 50, fill="blue",color="white") +
  labs(title = "histogram of price",x = "Price",y="Frequency")
#plotting the boxplot relating the no.of bedrooms and the price
ggplot(hprice1,aes(x=factor(bdrms) , y=price)) + geom_boxplot() + 
  labs(x="number of bedrooms", y="price")
#plotting a scatterplot between square ft and price 
ggplot(x,aes(x=sqrft,y=price)) + geom_point()+
      labs(title = "scatterplot of price vs square ft",x = "Square ft",y="Price")
#plotting a heatmap of the correlation of the data
heatmap(corr_data,
        col = colorRampPalette(c("blue","yellow","red"))(100),
        main = "Heatmap of correlation",
        xlab = "columns" ,
        ylab = "rows" )
legend( "topright",legend = c("low","medium","high"),
       fill=colorRampPalette(c("blue","yellow","red"))(3))
          
#Analysis of the data and cleaning the data        
scaled<-scale(x)
abs(scaled)
#finding the outliers of the data
outliers<-rowSums(abs(scaled) > 1)
x[!outliers,]
log(hprice1$price)
#square root of the area
sqrt(x$lotsize)

#bivariate regression analysis between price and square ft
lm_x <- lm(price ~ sqrft, data = hprice1)
summary(lm_x)

#bivariate regression analysis between price and bedrooms 
lm_x2 <- lm(price ~ bdrms, data = hprice1)
summary(lm_x2)

#multivariate regression analysis between price and square ft + bedrooms + colonial

lm_x3 <- lm(price ~ sqrft+bdrms+colonial, data = hprice1)
summary(lm_x3)

#stargazing all the regression analysis and analysing the data
install.packages("stargazer")
library(stargazer)
stargazer(lm_x,lm_x2,lm_x3,
          title = "Results for Hprice1 dataset",
          type= "text")

