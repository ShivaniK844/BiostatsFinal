install.packages("Epi")
library(Epi)
data("bdendo11")
View(bdendo11)

sbp.link="https://raw.githubusercontent.com/stan-pounds/Simple-Biostats-Program/main/setup-SBP.R"

# install.packages("ggplot2")   # only needed once, ever
library(ggplot2)


#Splitting the cancer and noncancer groups
cancergroup = bdendo11[bdendo11$d == 1, ]
noncancergroup = bdendo11[bdendo11$d== 0, ]

#In case you need any help!
help("bdendo11", package = "Epi")
help("bdendo", package = "Epi", help_type = "text")

#How many people are using estrogen therapy?
describe("est", cancergroup)
describe("est", noncancergroup)


bdendocopy2 <- bdendo11
View(bdendocopy2)
#Within each pair, lets assign estrogen therapy to 0 and no estrogen therapy to 1
bdendocopy2$est_num <- c(
  Yes = 0,
  No = 1
)[as.character(bdendocopy2$est)]
#Within each pair, subtract endometrial cancer from non endometrial cancer
#If discordant pair, it is either 1 or -1
#If it is concordant pair, then it is 0 (both didn't get estrogen therapy) or 2(both got estrogen therapy)
#sums of all the values to feed into mcnemars test
#When cancer pair had estrogen therapy, but noncancer group didn't
diffs <- numeric(63)

for (p in 1:63) {
  cancer <- bdendocopy2$est_num[bdendocopy2$set == p & bdendocopy2$d == 1]
  noncancer <- bdendocopy2$est_num[bdendocopy2$set == p & bdendocopy2$d == 0]
  
  diffs[p] <- cancer - noncancer
  
  if (cancer == 0 & noncancer == 0) {
    diffs[p] <- diffs[p] + 2
  }
}

diffs
length(diffs)
#If discordant pair, it is either 1 or -1
#If it is concordant pair, then it is 0 (both didn't get estrogen therapy) or 2(both got estrogen therapy)
#sums of all the values to feed into mcnemars test
#When cancer pair had estrogen therapy, but noncancer group didn't
sum(diffs == -1)
#When cancer pair didn't have estrogen therapy, but noncancer group did
sum(diffs == 1)
#When both had estrogen therapy
sum(diffs==2)
#When both didn't have estrogen therapy
sum(diffs==0)
#Make table for mcnemars
tbl <- matrix(c(27, 29, 3, 4),
              nrow = 2,
              byrow = TRUE)
#Asymptotic test
table1 <- matrix(c(27, 29, 3, 4), nrow = 2, byrow = TRUE)
mcnemar.test(table1)

#Same methodology applied for comorbidity analysis
#Convert yes hypertension to 0 and no hypertension to 1
#Within each pair, lets assign estrogen therapy to 0 and no estrogen therapy to 1
bdendocopy2$hyp_num <- c(
  Yes = 0,
  No = 1
)[as.character(bdendocopy2$hyp)]
View(bdendocopy2)
#Within each pair, subtract endometrial cancer from non endometrial cancer
#If discordant pair, it is either 1 or -1
#If it is concordant pair, then it is 0 (both didn't get estrogen therapy) or 2(both got estrogen therapy)
#sums of all the values to feed into mcnemars test
#When cancer pair had estrogen therapy, but noncancer group didn't
diffs <- numeric(63)

for (p in 1:63) {
  cancer <- bdendocopy2$hyp_num[bdendocopy2$set == p & bdendocopy2$d == 1]
  noncancer <- bdendocopy2$hyp_num[bdendocopy2$set == p & bdendocopy2$d == 0]
  
  diffs[p] <- cancer - noncancer
  
  if (cancer == 0 & noncancer == 0) {
    diffs[p] <- diffs[p] + 2
  }
}
#When cancer pair had hypertension, but noncancer group didn't
sum(diffs == -1)
#When cancer pair didn't have hypertension, but noncancer group did
sum(diffs == 1)
#When both had hypertension
sum(diffs==2)
#When both didn't have hypertension
sum(diffs==0)
#Asymptotic test
table2 <- matrix(c(8, 18, 13, 24), nrow = 2, byrow = TRUE)
mcnemar.test(table2)

#Now lets do the same for gallbladder disease!
bdendocopy2$gall_num <- c(
  Yes = 0,
  No = 1
)[as.character(bdendocopy2$gall)]
#Within each pair, subtract endometrial cancer from non endometrial cancer
#If discordant pair, it is either 1 or -1
#If it is concordant pair, then it is 0 (both didn't get estrogen therapy) or 2(both got estrogen therapy)
#sums of all the values to feed into mcnemars test
#When cancer pair had estrogen therapy, but noncancer group didn't
diffs <- numeric(63)

for (p in 1:63) {
  cancer <- bdendocopy2$gall_num[bdendocopy2$set == p & bdendocopy2$d == 1]
  noncancer <- bdendocopy2$gall_num[bdendocopy2$set == p & bdendocopy2$d == 0]
  
  diffs[p] <- cancer - noncancer
  
  if (cancer == 0 & noncancer == 0) {
    diffs[p] <- diffs[p] + 2
  }
}
#When cancer pair had gallbladder disease, but noncancer group didn't
sum(diffs == -1)
#When cancer pair didn't have gallbladder disease, but noncancer group did
sum(diffs == 1)
#When both had gallbladder disease
sum(diffs==2)
#When both didn't have gallbladder disease
sum(diffs==0)
#Found out answer!
binom.test(13, 13 + 5, p = 0.5) 
#Asymptotic test
table3 <- matrix(c(4, 13, 5, 41), nrow = 2, byrow = TRUE)
mcnemar.test(table3)

#How does duration of estrogen therapy treatment differ between cancer and noncancer groups
describe("dur", cancergroup, use.all = F) #12 people at 0, 6 people at 1, 12 people at 2, 10 people at 3, 17 people at 4
describe("dur", noncancergroup, use.all= F) # 39 people at 0, 7 people at 1, 3 people at 2, 4 people at 3, 9 people at 4

#First gotta make a variable where cancer or no cancer is made into a factor
bdendocopy2$d_factor <- factor(bdendocopy2$d, levels = 1:0, labels = c("Cancer", "Control"))

#Extract only those who said they had estrogen therapy
yestoest = bdendocopy2[bdendocopy2$est == "Yes", ]

#Fishers exact test for the duration
duration.tbl <- table(yestoest$d_factor, yestoest$dur)
duration.tbl
fisher.test(duration.tbl)

#Fishers exact test for the dose
dose.tbl <- table(yestoest$d_factor, yestoest$cest)
dose.tbl
fisher.test(dose.tbl)







#Mosaic plot for Duration
ggplot(na.omit(yestoest), aes(x = d_factor, fill = dur)) +
  geom_bar() + labs(
    x = "Cancer vs Control",
    y = "Count",
    title = "Duration of Estrogen Therapy Among Those Who Received it",
    fill = "Duration")
#Mosaic Plot for Estrogen Therapy,Yes or No
ggplot(bdendocopy2, aes(x = d_factor, fill = est)) +
  geom_bar() + labs(
    x = "Cancer vs Control",
    y = "Count",
    title = "Estrogen Therapy Usage",
    fill = "Yes or No")
#Mosaic Plot for Hypertension, Yes or No
ggplot(bdendocopy2, aes(x = d_factor, fill = hyp)) +
  geom_bar() + labs(
    x = "Cancer vs Control",
    y = "Count",
    title = "Presence of Hypertension",
    fill = "Yes or No")
#Mosaic Plot for Gallbladder Disease, Yes or No
ggplot(bdendocopy2, aes(x = d_factor, fill = gall)) +
  geom_bar() + labs(
    x = "Cancer vs Control",
    y = "Count",
    title = "Presence of Gallbladder Disease",
    fill = "Yes or No")
#Mosaic Plot for Dose of Estrogen Therapy Among Those Who Received It
ggplot(na.omit(yestoest), aes(x = d_factor, fill = cest)) +
  geom_bar() +
  labs(
    x = "Cancer vs Control",
    y = "Count",
    title = "Dosing of Estrogen Therapy Among Those Who Received It",
    fill = "Dose") 

  