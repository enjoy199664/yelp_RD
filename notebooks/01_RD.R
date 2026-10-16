library(rdpower)
library(rdrobust)
library(rddensity)
library(bigrquery)
library(readr)
library(dplyr)

bq_auth() 

query <- "select * from `portfolio-505404.yelp.df`"

tb <- bq_project_query("portfolio-505404", query)   
df <- bq_table_download(tb)  
df <- df %>% filter(last_comment_date > '2017-06-01', str_detect(categories, 'Restaurants'))

write_csv(df, "df.csv")
print(dim(df))
glimpse(df)
View(df)

# 최소 효과크기 추정 (데이터가 크면 너무 느림)
rdmde(data = cbind(df$approx_visitors, df$avg_stars), cutoff = 4.25, nsamples = 991, beta = 0.8)



# 처치 (평점:4.25에서 반올림) 여부에 따라서 실제로 가게 방문자 수에 증가가 보이는가?
rdplot(df$approx_visitors, df$avg_stars, c = 4.25) # 가게 평점이 4.5으로 반올림 되었다고 해서 뚜렷한 방문객 증가는 보이지 않음



# 맥크라리 검정: 처치가 적용 되는 연속형 변수는 연속적이며, 다른 조작이 가해지지 않아서 '점프'되는 부분이 없는가?
den <- rddensity(df$avg_stars, c = 4.25)
summary(den) # 유의확률 p_value 0.383 > 0.05, 조작이 가해지지 않았다라는 귀무가설 기각 실패
rdplotdensity(den, df$avg_stars) # 평점 4.25를 기준으로 나눈 밀도 그래프 확인 결과, 조작에 가능성이 적음 



# sharp RD: 정확히 4.25를 기준으로 가게 평점이 4.5 또는 4로 반올림 되었다
sharp <- rdrobust(df$approx_visitors, df$avg_stars, c = 4.25)
summary(sharp) # 결과 최적 bandwidth +- 0.192 기준 처치효과는 유의하지 않음. 즉, 평점 4.25에서 반올림 한다고 해서 큰 효과는 보지 못할 가능성이 큼
summary(rdrobust(df$approx_visitors, df$avg_stars, c =  4.25, covs = df2[, c("num_reviews_before_2017")]))


# fuzzy RD: 일부 매장은 4.25 미만의 평점을 가지더라도 4.5로 반올림 되었거나, 반대로 4.25 이상이라도 4.0으로 반올림 되었을 가능성이 있음
fuzzy <- rdrobust(df$approx_visitors, df$avg_stars, c = 4.25, fuzzy = df$sharp_treatment)
summary(fuzzy)



# ==============교차검증============================
# 기준선 평점 4.75 (반올림 4.5 또는 5) 
df0 <- df %>% mutate(sharp_treatment = ifelse(avg_stars >= 4.75, 1, 0))
df0 %>% filter(sharp_treatment == 1) %>% summarise(cnt = n()) # 4.75 이상 평점을 가진 표본은 오로지 27개 뿐

rdplot(df0$approx_visitors, df0$avg_stars, c = 4.75)
rdplotdensity(rddensity(df0$avg_stars, c = 4.75), df0$avg_stars)
summary(rddensity(df0$avg_stars, c = 4.75)) 
summary(rdrobust(df0$approx_visitors, df0$avg_stars, c = 4.75))

# 기준선 평점 3.75 (반올림 3.5 또는 4)
df2 <- df %>% mutate(sharp_treatment = ifelse(avg_stars >= 3.75, 1, 0))
View(df2)

rdplot(df2$approx_visitors, df2$avg_stars, c = 3.75)
rdplotdensity(rddensity(df2$avg_stars, c = 3.75), df2$avg_stars)
summary(rddensity(df2$avg_stars, c = 3.75)) # 유의확률 0.2686 < 0.05로 조작의 흔적 증거가 부족함
summary(rdrobust(df2$approx_visitors, df2$avg_stars, c = 3.75)) # 유의확률 0.072로 0.05보다 높아 귀무가설을 기각하나, 그 경계선에 위치함
# 즉, 만약 유의확률을 0.08까지 올려서 평점 반올림이 방문객 증가에 효과가 없는데 있다고 잘못 결론 내리는 일을 100번 중 8번까지는 감수하겠다고 한다면, 실제로 3.75 평점에 반올림 효과는 방문객 증가로 이어질 수 있다는 결론이 가능
# 처치효과는 약 17명 증가
summary(rdrobust(df2$num_reviews_before_2017, df2$avg_stars, c = 3.75))
summary(rdrobust(df2$approx_visitors, df2$avg_stars, c =  3.75, covs = df2[, c("num_reviews_before_2017")])) # 공변량 효과 제외 시, 유의수준 0.05에서 처치효과는 유의 (p=0.045). 평점 반올림은 약 17명 추가 방문객에 효과가 있음 (신뢰구간 0.4, 37 -> 최대 37명까지 증가) 


# 기준선 평점 3.25 (반올림 3.0 또는 3.5)
glimpse(df %>% filter(avg_stars <= 3.25)) # 68개의 표본
df3 <- df %>% mutate(sharp_treatment = ifelse(avg_stars >= 3.25, 1, 0))
View(df3)

rdplot(df3$approx_visitors, df3$avg_stars, c = 3.25)
rdplotdensity(rddensity(df3$avg_stars, c = 3.25), df3$avg_stars)
summary(rddensity(df3$avg_stars, c = 3.25))
summary(rdrobust(df3$approx_visitors, df3$avg_stars, c = 3.25)) # 유의하지 않음 (0.296)


# 기준선 평점 2.75 (반올림 2.5 또는 3.0)
glimpse(df %>% filter(avg_stars <= 2.75)) # 매장 18개로 표본 부족
df4 <- df %>% mutate(sharp_treatment = ifelse(avg_stars >= 2.75, 1, 0))

rdplot(df4$approx_visitors, df4$avg_stars, c = 2.75)
rdplotdensity(rddensity(df4$avg_stars, c = 2.75), df4$avg_stars)
summary(rddensity(df4$avg_stars, c = 2.75))
summary(rdrobust(df4$approx_visitors, df4$avg_stars, c = 2.75)) # 유의확률 0.112 > 0.05로 처치 효과가 없음. 다만 표본 부족으로 결과 해석 주의




