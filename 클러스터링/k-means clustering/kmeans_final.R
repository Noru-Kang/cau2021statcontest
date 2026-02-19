rm(list=ls())
########## 패키지 ##########
# install.packages("doParallel")
library(doParallel)

# install.packages("factoextra")
library(factoextra)

# install.packages("fpc")
library(fpc)

# install.packages("mclust")
library(mclust)


########## 데이터프레임 ##########
### csv로드 ###
df=read.csv(file="df_total_new.csv", encoding = "cp949")
# head(df)
# str(df)
df$X=NULL
df

### 결측치 확인 및 제거 ###
summary(is.na(df))
df = na.omit(df)
summary(is.na(df))
df
# df = scale(df[,4:7])
# write.csv(df,file="scale_df.csv")

##### k-means[지역별] #####
##### 주의점 #####
# 코드를 실행할때마다 클러스터가 바뀔수 있습니다. 하지만 선정 클러스터내부의 값들은 동일합니다.


##### 서울특별시 #####
### 데이터프레임 ###
df1 = scale(df[1:25,4:7])
df1[is.na(df1)] = 0
df1

### elbow ###
fviz_nbclust(df1, kmeans, method = "wss")
# k = 4
# mclustbic(참고용) #
# mclustBIC(df1)

### k-mean ###
kmeans.df1.fit = kmeans(df1,4, nstart = 100)
kmeans.df1.fit
kmeans.df1.fit$withinss
kmeans.df1.fit$center
### 중심값들 각각더하기 ###
dfc = data.frame(kmeans.df1.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df1.fit$cluster, kmeans.df1.fit$cluster == 1)
b
# 노원구, 은평구, 양천구, 강서구, 관악구, 강남구, 송파구, 강동구

### 단순 감염률만으로 클러스터를 정한다면 ###
# c = subset(kmeans.df1.fit$cluster, kmeans.df1.fit$cluster == 4)
# c
# 종로구, 중구 


##### 부산광역시 #####
### 데이터프레임 ###
df2 = scale(df[26:41,4:7])
df2[is.na(df2)] = 0
df2

### elbow ###
fviz_nbclust(df2, kmeans, method = "wss")
# k = 3
# mclustbic(참고용) #
# mclustBIC(df2)

### k-mean ###
kmeans.df2.fit = kmeans(df2,3, nstart = 100)
kmeans.df2.fit$withinss
kmeans.df2.fit$center

### 중심값들 각각더하기 ###
dfc = data.frame(kmeans.df2.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df2.fit$cluster, kmeans.df2.fit$cluster == 1)
b
# 동래구, 북구, 금정구, 강서구, 연제구, 수영구, 사상구, 기장군

### 단순 감염률만으로 클러스터를 정한다면 ###
# c = subset(kmeans.df2.fit$cluster, kmeans.df2.fit$cluster == 3)
# c
# 중구, 서구, 동구, 영도구


##### 대구광역시 #####
### 데이터프레임 ###
df3 = scale(df[42:49,4:7])
df3
df3[is.na(df3)] = 0

### elbow ###
fviz_nbclust(df3, kmeans, method = "wss")
# k = 1 따라서 mclust활용하여 가장 값이 높은 구를 선정하겠음

### mclustbic ###
mclustBIC(df3)

### m-clustering ###
mclust.df3.fit = Mclust(df3)
mclust.df3.fit.df = data.frame(class=mclust.df3.fit$classification,df3)
mclust.df3.fit.df

### 중심값들 각각더하기 ###
a = mclust.df3.fit.df['pop'] + mclust.df3.fit.df['traffic'] + mclust.df3.fit.df['live.space'] + mclust.df3.fit.df['ratio']
a
max(a)
# 달서구


##### 인천광역시 #####
### 데이터 프레임 ###
df4 = scale(df[50:58,4:7])
df4[is.na(df4)] = 0
df4

### elbow ###
fviz_nbclust(df4, kmeans, method = "wss")
# k = 1 따라서 mclust활용하여 가장 값이 높은 구를 선정하겠음

### mclustbic ###
mclustBIC(df4)

### m-clustering ###
mclust.df4.fit = Mclust(df4)
mclust.df4.fit.df = data.frame(class=mclust.df4.fit$classification,df4)
mclust.df4.fit.df

### 중심값들 각각더하기, 선정 ###
d = mclust.df4.fit.df['pop'] + mclust.df4.fit.df['traffic'] + mclust.df4.fit.df['live.space'] + mclust.df4.fit.df['ratio']
d # 부평구와 미추홀구가 같은 class 이므로 합쳐주겠다.
d[10, 1] = (d[8,1] +d[5,1])/2
d = d[-c(8,5),]
d
max(d)
# 부평구, 미추홀구


##### 광주광역시 #####
### 데이터프레임 ###
df5 = scale(df[59:63,4:7])
df5[is.na(df5)] = 0
df5

### elbow ###
fviz_nbclust(df5, kmeans, method = "wss")
# k = 1 따라서 mclusterling 진행

### mclsutbic ###
mclustBIC(df5)

### m-clustering ###
mclust.df5.fit = Mclust(df5)
mclust.df5.fit.df = data.frame(class=mclust.df5.fit$classification,df5)
mclust.df5.fit.df

### 중심값들 각각더하기, 선정 ###
a = mclust.df5.fit.df['pop'] + mclust.df5.fit.df['traffic'] + mclust.df5.fit.df['live.space'] + mclust.df5.fit.df['ratio']
a
max(a)
# 광산구


##### 대전광역시 #####
### 데이터프레임 ###
df6 = scale(df[64:78,4:7])
df6[is.na(df6)] = 0
df6

### elbow ###
fviz_nbclust(df6, kmeans, method = "wss")
# k=1이라 m-clustering 진행하겠음

### mclsutbic ###
mclustBIC(df6)

### m-clustering ###
mclust.df6.fit = Mclust(df6)
mclust.df6.fit.df = data.frame(class=mclust.df6.fit$classification,df6)
mclust.df6.fit.df

### 중심값들 각각더하기, 선정 ###
a = mclust.df6.fit.df['pop'] + mclust.df6.fit.df['traffic'] + mclust.df6.fit.df['live.space'] + mclust.df6.fit.df['ratio']
a
max(a)
# 유성구


##### 울산광역시 #####
df7 = scale(df[69:73,4:7])
df7[is.na(df7)] = 0
df7

### elbow ###
fviz_nbclust(df7, kmeans, method = "wss")
# k=1이라 m-clustering 진행하겠음

### mclsutbic ###
mclustBIC(df7)

### m-clustering ###
mclust.df7.fit = Mclust(df7)
mclust.df7.fit.df = data.frame(class=mclust.df7.fit$classification,df7)
mclust.df7.fit.df

### 중심값들 각각더하기, 선정 ###
a = mclust.df7.fit.df['pop'] + mclust.df7.fit.df['traffic'] + mclust.df7.fit.df['live.space'] + mclust.df7.fit.df['ratio']
a
max(a)
# 남구


##### 경기도 #####
### 데이터프레임 ###
df8 = scale(df[74:104,4:7])
df8[is.na(df8)] = 0
df8

### elbow ###
fviz_nbclust(df8, kmeans, method = "wss")
# k = 7
# mclustBIC(참고용) #
# mclustBIC(df8)

### k-mean ###
kmeans.df8.fit = kmeans(df8,7, nstart = 100)
kmeans.df8.fit$withinss
kmeans.df8.fit$center

### 중심값들 각각더하기 ###
dfc = data.frame(kmeans.df8.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df8.fit$cluster, kmeans.df8.fit$cluster == 4)
b
# 수원시, 성남시, 부천시, 고양시, 남양주시, 용인시, 화성시

### 감염률로만 본다면 ###
# c = subset(kmeans.df8.fit$cluster, kmeans.df8.fit$cluster == 3)
# c
# 동두천시


##### 강원도 #####
### 데이터 프레임 ###
df9 = scale(df[105:122,4:7])
df9[is.na(df9)] = 0
df9

### elbow ###
fviz_nbclust(df9, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df9)

### k-mean ###
kmeans.df9.fit = kmeans(df9,4, nstart = 100)
kmeans.df9.fit$withinss
kmeans.df9.fit$center

### 중심값들 각각더하기 ###
dfc = data.frame(kmeans.df9.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df9.fit$cluster, kmeans.df9.fit$cluster == 3)
b
# 춘천시, 원주시, 강릉시

### 단순감염률로만 본다면 ###
# c = subset(kmeans.df9.fit$cluster, kmeans.df9.fit$cluster == 2)
# c
# 동해시, 속초시, 홍천군, 평창군, 철원군, 양양군


##### 충청북도 #####
df10 = scale(df[123:133,4:7])
df10[is.na(df10)] = 0
df10

### elbow ###
fviz_nbclust(df10, kmeans, method = "wss")

# mclustBIC(참고용) ###
# mclustBIC(df10)

### k-mean ###
kmeans.df10.fit = kmeans(df10,7, nstart = 100)
kmeans.df10.fit$withinss
kmeans.df10.fit$center

### 중심값들 각각더하기 ###
dfc = data.frame(kmeans.df10.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df10.fit$cluster, kmeans.df10.fit$cluster == 5)
b
# 청주시

### 단순감염률로만 본다면 ###
# c = subset(kmeans.df10.fit$cluster, kmeans.df10.fit$cluster == 1)
# c
# 음성군


##### 충청남도 #####
### 데이터프레임 ###
df11 = scale(df[134:148,4:7])
df11[is.na(df11)] = 0
df11

### elbow ###
fviz_nbclust(df11, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df11)

### k-mean ###
kmeans.df11.fit = kmeans(df11,4, nstart = 100)
kmeans.df11.fit$withinss
kmeans.df11.fit$center

### 중심값들 각각 더하기 ###
dfc = data.frame(kmeans.df11.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df11.fit$cluster, kmeans.df11.fit$cluster == 1)
b
# 천안시, 아산시

### 단순 감염률로만 본다면 ###
# c = subset(kmeans.df11.fit$cluster, kmeans.df11.fit$cluster == 3)
# c
# 논산시, 당진시, 금산군, 부여군


##### 전라북도 #####
### 데이터프레임 ###
df12 = scale(df[149:162,4:7])
df12[is.na(df12)] = 0
df12

### elbow ###
fviz_nbclust(df12, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df12)

### k-mean ###
kmeans.df12.fit = kmeans(df12,4, nstart = 100)
kmeans.df12.fit$withinss
kmeans.df12.fit$center

### 중심값 각각더하기 ###
dfc = data.frame(kmeans.df12.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df12.fit$cluster, kmeans.df12.fit$cluster == 3)
b
# 전주시

### 단순감염률로만 본다면 ###
# c = subset(kmeans.df12.fit$cluster, kmeans.df12.fit$cluster == 1)
# c
# 순창군


##### 전라남도 #####
### 데이터프레임 ###
df13 = scale(df[163:184,4:7])
df13[is.na(df13)] = 0
df13

### elbow ###
fviz_nbclust(df13, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df13)

### k-mean ###
kmeans.df13.fit = kmeans(df13,5, nstart = 100)
kmeans.df13.fit$withinss
kmeans.df13.fit$center

### 중심값 각각 더하기 ###
dfc = data.frame(kmeans.df13.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
a = subset(kmeans.df13.fit$cluster, kmeans.df13.fit$cluster == 4)
a
# 목포시, 여수시, 순천시

### 단순 감염률로만 본다면 ###
# c = subset(kmeans.df13.fit$cluster, kmeans.df13.fit$cluster == 1)
# c
# 나주시, 광양시, 영암군


#### 경상북도 #####
df14 = scale(df[185:207,4:7])
df14[is.na(df14)] = 0
df14

### elbow ###
fviz_nbclust(df14, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df14)

### k-mean ###
kmeans.df14.fit = kmeans(df14,5, nstart = 100)
kmeans.df14.fit$withinss
kmeans.df14.fit$center

### 중심값 각각 더하기 ###
dfc = data.frame(kmeans.df14.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
a = subset(kmeans.df14.fit$cluster, kmeans.df14.fit$cluster == 5)
a
# 포항시, 구미시

### 단순 감염률로만 본다면 ###
# c = subset(kmeans.df14.fit$cluster, kmeans.df14.fit$cluster == 4)
# c
# 경주시, 김천시, 경산시, 청도군, 고령군, 칠곡군


##### 경상남도 #####
### 데이터프레임 ###
df15 = scale(df[208:225,4:7])
df15[is.na(df15)] = 0
df15

### elbow ###
fviz_nbclust(df15, kmeans, method = "wss")

# mclustBIC(참고용) #
# mclustBIC(df15)

### k-mean ###
kmeans.df15.fit = kmeans(df15,4, nstart = 100)
kmeans.df15.fit$withinss
kmeans.df15.fit$center

### 중심값 각각 더하기 ###
dfc = data.frame(kmeans.df15.fit$center)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)

### 클러스터 선정 ###
b = subset(kmeans.df15.fit$cluster, kmeans.df15.fit$cluster == 3)
b
# 창원시

### 단순 감염률로만 본다면 ###
# c = subset(kmeans.df15.fit$cluster, kmeans.df15.fit$cluster == 4)
# c
# 진주시, 사천시, 김해시, 양산시, 함안군, 창녕군


##### 제주특별자치도 #####
df16 = scale(df[226:227,4:7])
df16[is.na(df16)] = 0
df16

### 각각을 클러스터로 하여 더하기 ###
dfc = data.frame(df16)
a = dfc['pop'] + dfc['traffic'] + dfc['ratio'] + dfc['live.space']
a
max(a)
# 제주시, 감염률로만 봐도 제주시다


##### 세종특별자치시 #####
df17 = scale(df[226,4:7])
df17
# 세종시

