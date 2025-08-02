#Dependencies
library(tidyverse)
library(dplyr)

#Question 1
args <- commandArgs(trailingOnly = TRUE)
samplesFilePath <- args[1]
poolsFilePath <- args[2]
samplesDf <- read.table(file = samplesFilePath, header = TRUE, sep = ",")
poolsDf <- read.table(file = poolsFilePath, header = TRUE, sep = "\t", skip=1)
samplesRows <- nrow(samplesDf)
samplesCols <- ncol(samplesDf)
poolsRows <- nrow(poolsDf)
poolsCols <- ncol(poolsDf)
print(paste("Question 1a- number of rows in samples table:", samplesRows))
print(paste("Question 1b- number of coloumns in samples table:", samplesCols))
print(paste("Question 1c- number of rows in pools table:", poolsRows))
print(paste("Question 1d- number of coloumns in pools table:", poolsCols))

#Question 2
print("Question 2a- sample_id")
print("Question 2b- pool_id")

uniqueSampleIdDf <- samplesDf %>% distinct(sample_id, .keep_all = TRUE)
uniquePoolIdDf <- poolsDf %>% distinct(pool_id, .keep_all = TRUE)
print(paste("Question 2c- number of rows in samples table after removing duplicates:"
            , nrow(uniqueSampleIdDf)))
print(paste("Question 2d- number of rows in pools table after removing duplicates:"
            , nrow(uniquePoolIdDf)))

#Question 3
preMutateDf <- inner_join(uniqueSampleIdDf, uniquePoolIdDf, by="pool_id", 
                       na_matches = "never" )
joinedDf <- preMutateDf %>% mutate(pool_result = 
                                  recode(pool_result, "Negativ" = "Negative",
                                                     "negative" = "Negative", 
                                                     "positive"= "Positive"))
print("Question 3a- inner join")

#Question 4
poolResultPre <- preMutateDf %>% distinct(pool_result)%>% nrow()
poolResult <- joinedDf %>% distinct(pool_result)%>% nrow()
print(paste("Question 4a- number of optional values for pool_result", poolResultPre))
print(paste("Question 4b- number of logical options for pool_result", poolResult))

#Question 5
numPositivePools <- joinedDf %>% filter(pool_result=="Positive") %>% distinct(pool_id) %>% nrow()
kitsNum <- joinedDf %>% nrow()
print (paste("Question 5a- number of test kits required to test all samples individually", kitsNum))
numNegativePools <- joinedDf %>% filter(pool_result=="Negative") %>% distinct(pool_id) %>% nrow()
numPositivePoolsSamples <- joinedDf %>% filter(pool_result=="Positive") %>% distinct(sample_id) %>% nrow()

totalPools <- numPositivePools+numNegativePools+numPositivePoolsSamples
print (paste("Question 5b- number of test kits required to test all samples using the pooling scheme", totalPools))


pools5 <- joinedDf %>% 
  group_by(pool_id) %>% count(name="count") %>% filter(count==5) %>% pull(pool_id)

pools8 <- joinedDf %>% 
  group_by(pool_id) %>% count(name="count") %>% filter(count==8) %>% pull(pool_id)

samplesPools5 <- joinedDf %>% filter(pool_id %in%pools5)
samplesPools8 <- joinedDf %>% filter(pool_id %in%pools8)

positiveSamplesPools5 <- samplesPools5 %>% filter(result=="pos")
positiveSamplesPools8 <- samplesPools8 %>% filter(result=="pos")
samplePercentage5 <- positiveSamplesPools5 %>% nrow() / samplesPools5 %>% nrow() * 100
samplePercentage8 <- positiveSamplesPools8 %>% nrow() / samplesPools8 %>% nrow() * 100

print(paste("Question 5c- sample percentage tested positive in pools of 5:", round(samplePercentage5, digits=3)))
print(paste("Question 5d- sample percentage tested positive in pools of 8:", round(samplePercentage8, digits=3)))





