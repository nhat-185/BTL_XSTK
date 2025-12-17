dirty_data <- read.csv("D:/Download/dirty_data.csv")
head(dirty_data,10)

new_data<- dirty_data[,c("nearest_warehouse","order_price","delivery_charges","coupon_discount",
                         "customer_lat","customer_long","season","is_expedited_delivery",
                         "distance_to_nearest_warehouse")]
head(new_data,10)

library(questionr)
freq.na(new_data)

unique(new_data$nearest_warehouse)

new_data$nearest_warehouse[new_data$nearest_warehouse == "thompson"] <- "Thompson"
new_data$nearest_warehouse[new_data$nearest_warehouse == "nickolson"] <- "Nickolson"

unique(new_data$season)

new_data$season[new_data$season == "spring"] <- "Spring"
new_data$season[new_data$season == "summer"] <- "Summer"
new_data$season[new_data$season == "autumn"] <- "Autumn"
new_data$season[new_data$season == "winter"] <- "Winter"

#THONG KE MO TA
##BIEN LIEN TUC
describe_function <- function (x) {c( mean (x) ,sd(x) ,median (x) ,
                   quantile(x , probs =0.25) ,quantile (x , probs =0.75) ,min(x) ,max (x) ) }

describe_table<-apply (new_data [,c("order_price","delivery_charges","customer_lat",
                                    "customer_long","coupon_discount",
                                    "distance_to_nearest_warehouse") ] ,2 , describe_function )

rownames(describe_table) = c("mean","sd","median","Q1","Q3","min","max")
print(describe_table) 

##BIEN PHAN LOAI
table(new_data$nearest_warehouse)
table(new_data$season)
table(new_data$is_expedited_delivery)


#DO THI HISTOGRAM
library(ggplot2)
ggplot(new_data, aes(x=delivery_charges)) + geom_histogram(bins = 15,
                               fill = "deepskyblue", color = "black") +
labs(title = "Histogram of Delivery charges", x = "delivery_charges(USD)") 

#DO THI PHAN TAN
par ( mfrow =c(2 ,3) )
plot ( new_data $ order_price , new_data $ delivery_charges )
plot ( new_data $ customer_lat , new_data $ delivery_charges )
plot ( new_data $ customer_long , new_data $ delivery_charges )
plot ( new_data $ coupon_discount , new_data $ delivery_charges )
plot ( new_data $ distance_to_nearest_warehouse , new_data $ delivery_charges )


new_data_2 <- new_data

rm.out <- function(x, na.rm=TRUE, ...){
  qnt <- quantile(x, probs=c(.25, .75), na.rm = na.rm, ... )
  H <- 1.5 * IQR(x, na.rm = na.rm)
  y <- x
  y[x < (qnt[1] - H)] <- NA
  y[x > (qnt[2] + H)] <- NA
  y
}

new_data_2$order_price = rm.out(new_data_2$order_price)
new_data_2$customer_lat = rm.out(new_data_2$customer_lat)
new_data_2$distance_to_nearest_warehouse = rm.out(new_data_2$distance_to_nearest_warehouse)

freq.na(new_data_2)

#Xoa cac ngoai lai
new_data_2 <- na.omit(new_data_2)

#Ve lai do thi phan tan 
par ( mfrow = c(2 ,3) )
plot ( new_data_2 $ order_price , new_data_2 $ delivery_charges )
plot ( new_data_2 $ customer_lat , new_data_2 $ delivery_charges )
plot ( new_data_2 $ customer_long , new_data_2 $ delivery_charges )
plot ( new_data_2 $ coupon_discount , new_data_2 $ delivery_charges )
plot ( new_data_2 $ distance_to_nearest_warehouse , new_data_2 $ delivery_charges )

#Do thi BOXPLOT
par ( mfrow = c(1 ,1) )
boxplot(delivery_charges~nearest_warehouse,data=new_data,main="Boxplot of Delivery
Charges for Nearest Warehouse",col=c("cyan","red","orange") )

boxplot(delivery_charges~season,data=new_data,main="Boxplot of Delivery
Charges for Season",col=c("cyan","red","orange","purple") )

boxplot(delivery_charges~is_expedited_delivery,data=new_data,main="Boxplot of Delivery
Charges for Expedited Delivery",col=c("cyan","pink") )


# ANOVA SS PHÍ VẬN CHUYỂN GIỮA CÁC MÙA

# ĐỒ THỊ QQ PLOT
Spring_data<-subset(new_data_2,season=="Spring")
Summer_data<-subset(new_data_2,season=="Summer")
Autumn_data<-subset(new_data_2,season=="Autumn")
Winter_data<-subset(new_data_2,season=="Winter")

par(mfrow=c(2,2))
qqnorm(Spring_data$delivery_charges)
qqline(Spring_data$delivery_charges)
qqnorm(Summer_data$delivery_charges)
qqline(Summer_data$delivery_charges)
qqnorm(Autumn_data$delivery_charges)
qqline(Autumn_data$delivery_charges)
qqnorm(Winter_data$delivery_charges)
qqline(Winter_data$delivery_charges)

# SHAPIRO TEST
shapiro.test(Spring_data$delivery_charges)
shapiro.test(Summer_data$delivery_charges)
shapiro.test(Autumn_data$delivery_charges)
shapiro.test(Winter_data$delivery_charges)

#leveneTest
library(car)
leveneTest(delivery_charges~as.factor(season),data=new_data_2)

# PH TÍCH PHƯƠNG SAI 1 YẾU TỐ
anova <- aov( delivery_charges ~ season , data =new_data_2)
summary (anova)

# SS BỘI
TukeyHSD(anova)

# ĐỒ THỊ SS BỘI 
plot(TukeyHSD(anova))


####Hồi quy ĐA BIẾN
set.seed(1000)
train_index <- sample(seq_len(nrow(new_data_2)), size = 0.8 * nrow(new_data_2)) 
train_data <- new_data_2[train_index, ]
test_data <- new_data_2[-train_index, ]

model_1 <-lm(delivery_charges~. , train_data )
summary ( model_1)

model_2 <-lm(delivery_charges~. - order_price - customer_lat - coupon_discount , train_data )
summary (model_2)

##Kiểm tra giả định mô hình
par(mfrow=c(2,2))
plot(model_2)

#VIF
library(car)
vif(model_2)