# setting working directory
setwd("C:/Users/School/Desktop")
library(readxl)
SPRINGFIELD <- read_excel("Springfield Coded Students Questionnaire Data 2026 -.xlsx")
View(SPRINGFIELD)


#loaading second dataset
practice <- read_excel("practice.xlsx")
View(practice)


# Loading needed libraries.
library(summarytools)
library(dplyr)

# Findingout names of variables in the dataset
names(SPRINGFIELD)


## DATA CLEANING

 # checking for duplicated Respondent ID .Its only tested on unique identifies.

duplicated(SPRINGFIELD$Respondent_ID)

# Replacing codes generated with the exact data entry
# Factor tells R to consider codes(1,2,3,4) as categories not math numbers.
# level tells R the exact codes availabels 
# Labels helps in attaching a category to the codes in their respective order.
# Freq helps in giving percentage proportion of each category.it is got from summary tool libray


# Deleting certain unnecessary row 
# n is the unnecessary row number to be deleted

SPRINGFIELD <- SPRINGFIELD[-1,]


## DETERMINING OUTLIERS
# outliers can be replaced with  mean incase they are not true values.
# if they are true values,they can be left.
# in the presence of outliers,Mean is not used but instead median is used for analysis since it is not affected by outlier effect.

boxplot(practice$Sales,
        main="Boxpot of sales",
        ylab="sales",
        col="skyblue")

# getting exact outliers
boxplot.stats(practice$Sales)$out

mean(practice$Sales)
median(practice$Sales)
 # from the two results of mean and median,
# mean is inflated because of the effect of outlier.
# median is robust, not affected by outliers so it is the correct statistic 


### univariate analysis for each category.
SPRINGFIELD$Q1_Class <- factor(SPRINGFIELD$Q1_Class ,
                                levels =c("1","2","3","4","5"),
                                labels=c("S1","S2","S3","S4","S5"))
freq(SPRINGFIELD$Q1_Class)


SPRINGFIELD$Q3_Residency <- factor(SPRINGFIELD$Q3_Residency,
                               levels =c("1","2","88","99"),
                               labels=c("Boarding","Day","Invalid","Missing"))
View(data.frame(freq(SPRINGFIELD$Q3_Residency)))

# Replacing entry of a certain row and column with the specific entry

SPRINGFIELD$Q3_Residency[SPRINGFIELD$Respondent_ID=="001"] <- "Boarding"

SPRINGFIELD$Q4_Tenure[SPRINGFIELD$Respondent_ID=="127"] <- "0-1 yr"
SPRINGFIELD$Q4_Tenure[SPRINGFIELD$Respondent_ID=="079"] <- "4+ yrs"
SPRINGFIELD$Q4_Tenure[SPRINGFIELD$Respondent_ID=="066"] <- "4+ yrs"


SPRINGFIELD$Q4_Tenure <- factor(SPRINGFIELD$Q4_Tenure,
                                   levels =c("1","2","3","88","99"),
                                   labels=c("0-1 yr","2-3 yrs","4+ yrs","Invalid","Missing"))
freq(SPRINGFIELD$Q4_Tenure)


SPRINGFIELD$Q5_Orphan <- factor(SPRINGFIELD$Q5_Orphan,
                                levels =c("1","2","3","4","88","99"),
                                labels=c("NO","single","Double","Yes(Unspec)","Invalid","Missing"))
SPRINGFIELD$Q5_Orphan[SPRINGFIELD$Respondent_ID=="082"] <- "NO"
SPRINGFIELD$Q5_Orphan[SPRINGFIELD$Respondent_ID=="127"] <- "NO"
freq(SPRINGFIELD$Q5_Orphan)


SPRINGFIELD$Q6_Decision_Maker<- factor(SPRINGFIELD$Q6_Decision_Maker,
                                levels =c("1","2","3","4","5","6","7","8","9","10"),
                                labels=c("Mother","Father","Sister","Brother","Church/spiritual leader","Uncle","Aunt","Grandparent","NGO","Other"))
freq(SPRINGFIELD$Q6_Decision_Maker)

# who pays for your school fees

SPRINGFIELD$Q7_Aunt <- factor(SPRINGFIELD$Q7_Aunt,
                                   levels =c("1","88","99"),
                                   labels=c("Aunt","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Aunt)

SPRINGFIELD$Q7_Mother <- factor(SPRINGFIELD$Q7_Mother ,
                              levels =c("1","88","99"),
                              labels=c("Mother","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Mother)

SPRINGFIELD$Q7_Father <- factor(SPRINGFIELD$Q7_Father,
                                levels =c("1","88","99"),
                                labels=c("Father","Invalid","Missing"))

freq(SPRINGFIELD$Q7_Father)

SPRINGFIELD$Q7_Sister <- factor(SPRINGFIELD$Q7_Sister,
                                levels =c("1","88","99"),
                                labels=c("Sister","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Sister)

SPRINGFIELD$Q7_Brother <- factor(SPRINGFIELD$Q7_Brother,
                                levels =c("1","88","99"),
                                labels=c("Brother","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Brother)

SPRINGFIELD$Q7_Uncle <- factor(SPRINGFIELD$Q7_Uncle,
                                 levels =c("1","88","99"),
                                 labels=c("Uncle","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Uncle)

SPRINGFIELD$Q7_Grandparent <- factor(SPRINGFIELD$Q7_Grandparent,
                               levels=c("1","88","99"),
                               labels=c("Grandparent","Invalid","Missing"))
freq(SPRINGFIELD$Q7_Grandparent)

SPRINGFIELD$Q7_NGO<- factor(SPRINGFIELD$Q7_NGO,
                                     levels =c("1","88",99),
                                     labels=c("NGO","Invalid","Missing"))
freq(SPRINGFIELD$Q7_NGO)


SPRINGFIELD$Q8_Religion<- factor(SPRINGFIELD$Q8_Religion,
                                       levels =c("1","2","3","4","5","6","7"),
                                       labels=c("Catholic","Anglican / COU ","Born Again / Pentecostal","Muslim / Islam","SDA","Other","None"))

freq(SPRINGFIELD$Q8_Religion)

# means of information acquision about springfield
SPRINGFIELD$Q9_TV_Radio<- factor(SPRINGFIELD$Q9_TV_Radio,
                            levels =c("1","0","99"),
                            labels=c("TV_Radio","NA","Missing"))
freq(SPRINGFIELD$Q9_TV_Radio)

SPRINGFIELD$Q9_Social_Media<- factor(SPRINGFIELD$Q9_Social_Media,
                                 levels =c("1","0","99"),
                                 labels=c("Social_Media","NA","Missing"))
freq(SPRINGFIELD$Q9_Social_Media)

SPRINGFIELD$Q9_Brand_Ambassador <- factor(SPRINGFIELD$Q9_Brand_Ambassador,
                                     levels =c("1","0","99"),
                                     labels=c("Brand_Ambassador","NA","Missing"))

freq(SPRINGFIELD$Q9_Brand_Ambassador)

SPRINGFIELD$Q9_Family_Referral <- factor(SPRINGFIELD$Q9_Family_Referral ,
                                          levels =c("1","0","99"),
                                          labels=c("Family_Referral","NA","Missing"))
freq(SPRINGFIELD$Q9_Family_Referral)

SPRINGFIELD$Q9_Alumnus <- factor(SPRINGFIELD$Q9_Alumnus ,
                                         levels =c("1","0","99"),
                                         labels=c("Alumnus","NA","Missing"))

freq(SPRINGFIELD$Q9_Alumnus)

SPRINGFIELD$Q9_Church_Outreach <- factor(SPRINGFIELD$Q9_Church_Outreach ,
                                 levels =c("1","0","99"),
                                 labels=c("Church_Outreach","NA","Missing"))

freq(SPRINGFIELD$Q9_Church_Outreach)

SPRINGFIELD$Q9_Primary_Visit <- factor(SPRINGFIELD$Q9_Primary_Visit ,
                                         levels =c("1","0","99"),
                                         labels=c("Primary_Visit","NA","Missing"))

freq(SPRINGFIELD$Q9_Primary_Visit)

SPRINGFIELD$Q9_Door_to_Door <- factor(SPRINGFIELD$Q9_Door_to_Door ,
                                       levels =c("1","0","99"),
                                       labels=c("Door_to_Door","NA","Missing"))
freq(SPRINGFIELD$Q9_Door_to_Door)

SPRINGFIELD$Q9_Renovations <- factor(SPRINGFIELD$Q9_Renovations ,
                                      levels =c(1,0,99),
                                      labels=c("Renovations","NA","Missing"))

freq(SPRINGFIELD$Q9_Renovations)

# Reasons that may prompt you to leave the school
SPRINGFIELD$Q17_Leave_Reason <- factor(SPRINGFIELD$Q17_Leave_Reason,
                                      levels =c("1","2","3","4","5","6","7","8"),
                                      labels=c("Fees/Financial","Food/Welfare","Strictness/Rules","Academics","Facilities/Environment","Distance/Relocation","None/Would not leave","Other"))
freq(SPRINGFIELD$Q17_Leave_Reason)

SPRINGFIELD$Q19_Peer_Left <- factor(SPRINGFIELD$Q19_Peer_Left,
                                       levels =c("1","2","3","4","5","6","7","8"),
                                       labels=c("Fees/Financial hardship","Indiscipline/Expulsion","Poor academic performance","Pregnancy/Early marriage","Family relocation/Transfer","Health/Personal","Do not know/None","Other"))
 
# Influence that the following initiatives had on your decision to join the school
SPRINGFIELD$Q12_Mattresses <- factor(SPRINGFIELD$Q12_Mattresses,
                                    levels =c("1","2","3","4","88","99"),
                                    labels=c("No Influence","Weak Influence ","Moderate Influence","Strong Influence","Invalid","Missing"))
freq(SPRINGFIELD$Q12_Mattresses)

SPRINGFIELD$Q12_Adverts<- factor(SPRINGFIELD$Q12_Adverts,
                                     levels=c("1","2","3","4","88","99"),
                                     labels=c("No Influence","Weak Influence ","Moderate Influence","Strong Influence","Invalid","Missing"))
freq(SPRINGFIELD$Q12_Adverts)

SPRINGFIELD$Q12_Outreach<- factor(SPRINGFIELD$Q12_Outreach,
                                 levels =c("1","2","3","4","88","99"),
                                 labels=c("No Influence","Weak Influence ","Moderate Influence","Strong Influence","Invalid","Missing"))
freq(SPRINGFIELD$Q12_Outreach)

SPRINGFIELD$Q12_Peers<- factor(SPRINGFIELD$Q12_Peers,
                                  levels =c("1","2","3","4","88","99"),
                                  labels=c("No Influence","Weak Influence ","Moderate Influence","Strong Influence","Invalid","Missing"))
freq(SPRINGFIELD$Q12_Peers)

SPRINGFIELD$Q12_Renovations<- factor(SPRINGFIELD$Q12_Renovations,
                               levels =c(1,2,3,4,88,99),
                               labels=c("No Influence","Weak Influence ","Moderate Influence","Strong Influence","Invalid","Missing"))
freq(SPRINGFIELD$Q12_Renovations)


# Single factor that influenced joining the school
SPRINGFIELD$Q10_Enrol_Factor <- factor(SPRINGFIELD$Q10_Enrol_Factor,
                                    levels =c("1","2","3","4","5","6","7","8","9","10","11","12"),
                                    labels=c("Academic performance/UNEB","Affordability/Fees/Bursaries","Free mattresses/Incentives","Peer/Brand ambassador","Parent/Family advicer","Physical appearance/Renovations","Discipline/Morals","Co-curricular (Sports/MDD)","Media adverts","School outreach/Primary visits","Proximity/Near home","Other"))

freq(SPRINGFIELD$Q10_Enrol_Factor)


SPRINGFIELD$Q11_Effective_Strategy <- factor(SPRINGFIELD$Q11_Effective_Strategy,
                                       levels =c("1","2","3","4","5","6","7","8","9","10","11","12"),
                                       labels=c("Academic performance/UNEB","Affordability/Fees/Bursaries","Free mattresses/Incentives","Peer/Brand ambassador","Parent/Family advicer","Physical appearance/Renovations","Discipline/Morals","Co-curricular (Sports/MDD)","Media adverts","School outreach/Primary visits","Proximity/Near home","Other"))
freq(SPRINGFIELD$Q11_Effective_Strategy)


SPRINGFIELD$Q13_Best_Attraction <- factor(SPRINGFIELD$Q13_Best_Attraction ,
                                             levels =c("1","2","3","4","5","6","7","8","9","10","11","12"),
                                             labels=c("Academic performance/UNEB","Affordability/Fees/Bursaries","Free mattresses/Incentives","Peer/Brand ambassador","Expand sports/entertainment/clubs","Physical appearance/Renovations","Discipline/Morals","Co-curricular (Sports/MDD)","Media adverts","School outreach/Primary visits","Proximity/Near home","Other"))
freq(SPRINGFIELD$Q13_Best_Attraction)

# Recommendations that can make the schhool more attractive,Rank1,Rank2 and Rank3, ranks reflects  high level of recommendation.
SPRINGFIELD$Q14_Rec_Rank1<- factor(SPRINGFIELD$Q14_Rec_Rank1 ,
                                          levels =c("1","2","3","4","5","6","7","8","9"),
                                          labels=c("Improve diet/meals","Improve academics/labs","Reduce fees/more bursaries","Upgrade infrastructure","Expand sports/entertainment/clubs","Improve sanitation/water/health","Review strict rules","Increase advertising/outreach","Other"))
freq(SPRINGFIELD$Q14_Rec_Rank1)

SPRINGFIELD$Q14_Rec_Rank2<- factor(SPRINGFIELD$Q14_Rec_Rank2 ,
                                   levels =c("1","2","3","4","5","6","7","8","9"),
                                   labels=c("Improve diet/meals","Improve academics/labs","Reduce fees/more bursaries","Upgrade infrastructure","Expand sports/entertainment/clubs","Improve sanitation/water/health","Review strict rules","Increase advertising/outreach","Other"))
freq(SPRINGFIELD$Q14_Rec_Rank2)

SPRINGFIELD$Q14_Rec_Rank3<- factor(SPRINGFIELD$Q14_Rec_Rank3 ,
                                   levels =c("1","2","3","4","5","6","7","8","9"),
                                   labels=c("Improve diet/meals","Improve academics/labs","Reduce fees/more bursaries","Upgrade infrastructure","Expand sports/entertainment/clubs","Improve sanitation/water/health","Review strict rules","Increase advertising/outreach","Other"))
View(data.frame(freq(SPRINGFIELD$Q14_Rec_Rank3)))


# Which marketing strategy sghould the school abandon
SPRINGFIELD$Q15_Abandon_Strategy<- factor(SPRINGFIELD$Q15_Abandon_Strategy ,
                                   levels =c("1","2","3","4","5","6","7","8"),
                                   labels=c("None / Keep all","Door-to-door mobilization","TV/Radio adverts","Social media adverts","Free mattresses/giveaways","Brand ambassadors","Primary school visits","Other"))

View(data.frame(freq(SPRINGFIELD$Q15_Abandon_Strategy)))

View(data.frame(freq(SPRINGFIELD$Q18_Stay_Reason)))
View(data.frame(freq(SPRINGFIELD$Q19_Raw_Word)))

SPRINGFIELD$Q16_Payer_Relation<- factor(SPRINGFIELD$Q16_Payer_Relation ,
                                          levels =c("1","2","3","4","5","6"),
                                          labels=c("Biological Parent(s)","Sibling","Extended Family (Uncle/Aunt/Grandparent)","Non-blood Guardian","Institutional Sponsor (NGO/Church)","Self-sponsored"))
View(data.frame(freq(SPRINGFIELD$Q16_Payer_Relation)))


ctable(y=SPRINGFIELD$Q2_Gender, x=SPRINGFIELD$Q18_Stay_Reason,prop = "r")

SPRINGFIELD$Q2_Gender <- factor(SPRINGFIELD$Q2_Gender,
                                levels =c("1","2","8","99"),
                                labels=c("Male","Female","Invalid","Missing"))
freq(SPRINGFIELD$Q2_Gender)



SPRINGFIELD$Q2_Gender[SPRINGFIELD$Respondent_ID=="102"] <- "Female"



SPRINGFIELD$Q18_Stay_Reason <- factor(SPRINGFIELD$Q18_Stay_Reason,
                                      levels =c("1","2","3","4","5","6","7"),
                                      labels=c("Academics/Quality education","Friends/Belonging","Discipline/Morals","Affordability/Bursary","Co-curricular/Talent","Stability/Candidate class","Other"))


#### Drawing a piechart.
#getting counts of category
class<- table(SPRINGFIELD$Q1_Class)

# getting required packages for drawing a 3D piechart, pilotrix

install.packages("plotrix")
library(plotrix)

pie3D(class,
      labels = paste(names(class),round(class/sum(class)*100),"%"),
      main = "class piechart",
      col = c("skyblue","orange","green","red","pink"),
      explode=0.1)

# Histogram
hist(practice$Sales,
     main = "Sales histogram",
     xlab ="sales",
     col="skyblue",
     border = "white")
# xlab=x-axis,col= colour of bars, border=specific border color

# Abar graph
#getting counts of category
class<- table(SPRINGFIELD$Q1_Class)

barplot(class,
        main = "A bar graph showing class frequencies",
        xlab = "class",
        ylab = "counts",
        col = c("blue","red","yellow","green","pink"))



