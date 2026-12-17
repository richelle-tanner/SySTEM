#membership fees analysis
#original: RLT 17Jun25
#updated 30Jun25 with revised dataset
#minor updated 26Aug25 for first journal submission 
#update 5Jan26 with AIBS subset dataset

library(ggplot2)
library(dplyr)
library(tidyr)
library(lme4)
library(nlme)

safe_colorblind_palette <- c("#88CCEE", "#CC6677", "#DDCC77", "#117733", "#332288", "#AA4499", 
                             "#44AA99", "#999933", "#882255", "#661100", "#6699CC", "#888888")

#import data
memFee <- read.csv("~/Documents/SySTEM/membership fee equity manuscript/MembershipFees_cleanData_update.csv")
memFee$membership_fee <- as.numeric(memFee$membership_fee)
memFee$annual.meeting_registration.fee <- as.numeric(memFee$annual.meeting_registration.fee)

length(table(memFee$Society)) #166 societies

AIBS <- read.csv("~/Documents/SySTEM/membership fee equity manuscript/MembershipFees_cleanData_onlyAIBS.csv")

length(table(AIBS$Society)) #16 societies - 9.6% of total dataset

#percentage offered by each society in each category
#learning
memFee$Learning_perc <- rowMeans(memFee[, c(14:15)], na.rm = TRUE) * 100
AIBS$Learning_perc <- rowMeans(AIBS[, c(14:15)], na.rm = TRUE) * 100

#publishing
memFee$Publishing_perc <- rowMeans(memFee[, c(16:21)], na.rm = TRUE) * 100
AIBS$Publishing_perc <- rowMeans(AIBS[, c(16:21)], na.rm = TRUE) * 100

#networking
memFee$Networking_perc <- rowMeans(memFee[, c(22:28)], na.rm = TRUE) * 100
AIBS$Networking_perc <- rowMeans(AIBS[, c(22:28)], na.rm = TRUE) * 100

#other
memFee$Other_perc <- rowMeans(memFee[, c(29:32)], na.rm = TRUE) * 100
AIBS$Other_perc <- rowMeans(AIBS[, c(29:32)], na.rm = TRUE) * 100

#all benefits
memFee$allBen_perc <- rowMeans(memFee[, c(14:32)], na.rm = TRUE) * 100
AIBS$allBen_perc <- rowMeans(AIBS[, c(14:32)], na.rm = TRUE) * 100

#look at benefits summary for all but non-members
memFee_noNonMem <- memFee[-which(memFee$membership_type == "non-member"),]
mean(memFee_noNonMem$Learning_perc) #45.79%
mean(memFee_noNonMem$Publishing_perc) #49.25%
mean(memFee_noNonMem$Networking_perc) #65.32%
mean(memFee_noNonMem$Other_perc) #20.45%
mean(memFee_noNonMem$allBen_perc) #48.74%

max(memFee_noNonMem$allBen_perc) #92.11%
min(memFee_noNonMem$allBen_perc) #10.53%

colMeans(memFee_noNonMem[,c(14:32)]) #lowest is reciprocal membership (0.075) and highest is grants/awards eligibility (0.84)

#for AIBS
AIBS_noNonMem <- AIBS[-which(AIBS$membership_type == "non-member"),]
mean(AIBS_noNonMem$Learning_perc) #25.52%
mean(AIBS_noNonMem$Publishing_perc) #44.97%
mean(AIBS_noNonMem$Networking_perc) #66.07%
mean(AIBS_noNonMem$Other_perc) #7.29%
mean(AIBS_noNonMem$allBen_perc) #42.76%

max(AIBS_noNonMem$allBen_perc) #52.63%
min(AIBS_noNonMem$allBen_perc) #15.79%

colMeans(AIBS_noNonMem[,c(14:32)]) #lowest is insurance (0) and highest is grants/awards eligibility (0.89)


#dataset of just society size and paid staff
sizeStaffSubset <- memFee[ !is.na(memFee$Society.Size), ]
sizeStaffSubset_AIBS <- AIBS[ !is.na(AIBS$Society.Size), ]

#registration vs membership fee, colored by membership type
#take out life ones for this
memFee_noLife <- memFee[-which(memFee$membership_type == "life"),] #37 life memberships
mean(na.omit(memFee[which(memFee$membership_type == "life"),5])) #$2111.87 lifetime membership fee
memFee_noLifeNonMem <- memFee_noLife[-which(memFee_noLife$membership_type == "non-member"),]

AIBS_noLife <- AIBS[-which(AIBS$membership_type == "life"),] #10 life memberships
mean(na.omit(AIBS[which(AIBS$membership_type == "life"),5])) #$1822.90 lifetime membership fee
AIBS_noLifeNonMem <- AIBS_noLife[-which(AIBS_noLife$membership_type == "non-member"),]

#custom colors for plot
plot_col <- c("grey", "grey", safe_colorblind_palette[1], safe_colorblind_palette[8], "grey",
              "grey", "grey", "grey", safe_colorblind_palette[3], "grey", "grey", safe_colorblind_palette[4],
              safe_colorblind_palette[5], rep(safe_colorblind_palette[6], 7))
#add trend line for all points
ggplot(memFee_noLifeNonMem, aes(x=membership_fee, y=annual.meeting_registration.fee)) +
  geom_point(aes(group=membership_type, color=membership_type)) +
  theme_bw() +
  scale_color_manual(values=plot_col) +
  xlab("Membership Fee ($ USD)") +
  ylab("Annual Meeting Registration Fee ($ USD)") +
  geom_smooth(method=lm, se=F, color="black")

ggplot(AIBS_noLifeNonMem, aes(x=membership_fee, y=annual.meeting_registration.fee)) +
  geom_point(aes(group=membership_type, color=membership_type)) +
  theme_bw() +
  scale_color_manual(values=plot_col) +
  xlab("Membership Fee ($ USD)") +
  ylab("Annual Meeting Registration Fee ($ USD)") +
  geom_smooth(method=lm, se=F, color="black")

#full color version for supplement
ggplot(memFee_noLifeNonMem, aes(x=membership_fee, y=annual.meeting_registration.fee)) +
  geom_point(aes(group=membership_type, color=membership_type)) +
  theme_bw() +
  geom_smooth(method=lm, se=F, color="black") +
  xlab("Membership Fee ($ USD)") +
  ylab("Annual Meeting Registration Fee ($ USD)")

summary(aov(annual.meeting_registration.fee ~ membership_fee * membership_type, data=memFee_noLifeNonMem)) #both significant, not interaction
summary(aov(annual.meeting_registration.fee ~ membership_fee * membership_type, data=AIBS_noLifeNonMem)) #both significant, not interaction

#summary stats - average meeting and membership costs, average % of benefits offered
mean(memFee_noLifeNonMem$membership_fee) #$87.88
hist(memFee_noLifeNonMem$membership_fee)

mean(AIBS_noLifeNonMem$membership_fee) #$50.27
hist(AIBS_noLifeNonMem$membership_fee)

fees_type <- memFee %>%
  group_by(membership_type) %>%
  summarize(median = median(membership_fee),
            mean = mean(membership_fee),
            sd = sd(membership_fee))

fees_type_AIBS <- AIBS %>%
  group_by(membership_type) %>%
  summarize(median = median(membership_fee),
            mean = mean(membership_fee),
            sd = sd(membership_fee))

mean(na.omit(memFee_noLifeNonMem$annual.meeting_registration.fee)) #$463.68
hist(memFee_noLifeNonMem$annual.meeting_registration.fee)
mean(na.omit(memFee[which(memFee$membership_type == "non-member"),9])) #$873.12
hist(memFee[which(memFee$membership_type == "non-member"),9])

mean(memFee_noLifeNonMem$allBen_perc) #48.81%
mean(memFee_noLifeNonMem$Learning_perc) #46.18%
mean(memFee_noLifeNonMem$Publishing_perc) #49.28%
mean(memFee_noLifeNonMem$Networking_perc) #65.34%
mean(memFee_noLifeNonMem$Other_perc) #20.51%

mean(AIBS_noLifeNonMem$allBen_perc) #42.50%
mean(AIBS_noLifeNonMem$Learning_perc) #25.58%
mean(AIBS_noLifeNonMem$Publishing_perc) #44.67%
mean(AIBS_noLifeNonMem$Networking_perc) #65.78%
mean(AIBS_noLifeNonMem$Other_perc) #6.98%

#how many societies offer the full spectrum of our membership categories
membership_counts <- memFee %>%
  group_by(Society, membership_type) %>%
  summarise(count = n(), .groups = 'drop')
membership_wide <- membership_counts %>%
  pivot_wider(names_from = membership_type, values_from = count, values_fill = 0)
summaryMembershipTypes <- colSums(membership_wide[,c(2:23)]) #top categories were regular, trainee, retired
#37 life memberships
#62 emerging nations
#63 early career (not in school, within time period of graduation)
#68 affiliate (non-voting)
#26 K-12 educator
#all trainee categories together: undergrad (44), undergrad or grad (96), postgrad (34), graduate (47), undergrad/grad/postgrad (2), grad/postgrad (3), any student (3)

numMembership_types <- memFee %>%
  group_by(Society) %>%
  summarise(count = n(), .groups = 'drop')
min(numMembership_types$count) #2: American Alpine Club / Institute on Religion in an Age of Science / International Society for Educational Planning
max(numMembership_types$count) #12 - Botanical Society of America
mean(numMembership_types$count) #5.81
sd(numMembership_types$count) #1.74
median(numMembership_types$count) #6

#how many societies use sliding scales and what are the options
sum(memFee$membership_sliding.scale) #161 instances
slidingScale_counts <- memFee %>%
  group_by(Society) %>%
  summarise(count = sum(membership_sliding.scale))
#American Astronomical Society and American Educational Research Association had 8 sliding scale options
zero_count_rows_AIBS <- slidingScale_counts_AIBS %>%
  filter(count == 0) #there are 8 that don't do sliding scale, this is 50%

sum(AIBS$membership_sliding.scale) #13 instances
slidingScale_counts_AIBS <- AIBS %>%
  group_by(Society) %>%
  summarise(count = sum(membership_sliding.scale))
#American Astronomical Society and American Educational Research Association had 8 sliding scale options
zero_count_rows <- slidingScale_counts %>%
  filter(count == 0) #there are 82 that don't do sliding scale, this is 50.9%

#whats the most popular membership type to have a sliding scale - regular (52), emerging nations (22), early career (16)
slidingScale_memCounts <- memFee %>%
  group_by(membership_type) %>%
  summarise(count = sum(membership_sliding.scale))

table(memFee$membership_sliding.scale.type)
#summed the most popular ones (including the rows that have multiple):
#career stage - 32
#country of residence - 41
#income - 50
#hardship - 32

#compare all regulars
regular <- subset(memFee, membership_type == "regular")
mean(regular$Learning_perc) #45.86%
mean(regular$Publishing_perc) #49.31%
mean(regular$Networking_perc) #65.85%
mean(regular$Other_perc) #20.34%

regular_AIBS <- subset(AIBS, membership_type == "regular")
mean(regular_AIBS$Learning_perc) #28.13%
mean(regular_AIBS$Publishing_perc) #45.31%
mean(regular_AIBS$Networking_perc) #62.5%
mean(regular_AIBS$Other_perc) #7.81%

#compare all trainees (multiple categories here)
trainee <- memFee[grepl("trainee", memFee$membership_type, ignore.case = TRUE), ]
mean(trainee$Learning_perc) #46.07%
mean(trainee$Publishing_perc) #47.31%
mean(trainee$Networking_perc) #65.75%
mean(trainee$Other_perc) #18.50%

trainee_AIBS <- AIBS[grepl("trainee", AIBS$membership_type, ignore.case = TRUE), ]
mean(trainee_AIBS$Learning_perc) #30%
mean(trainee_AIBS$Publishing_perc) #41.67%
mean(trainee_AIBS$Networking_perc) #69.14%
mean(trainee_AIBS$Other_perc) #6%

#compare all early career
ECR <- subset(memFee, membership_type == "early career")
mean(ECR$Learning_perc) #56.35%
mean(ECR$Publishing_perc) #55.56%
mean(ECR$Networking_perc) #67.23%
mean(ECR$Other_perc) #26.59%

ECR_AIBS <- subset(AIBS, membership_type == "early career")
mean(ECR_AIBS$Learning_perc) #28.57%
mean(ECR_AIBS$Publishing_perc) #51.19%
mean(ECR_AIBS$Networking_perc) #53.06%
mean(ECR_AIBS$Other_perc) #10.71%

#compare all retired
retired <- subset(memFee, membership_type == "retired")
mean(retired$Learning_perc) #45.12%
mean(retired$Publishing_perc) #49.61%
mean(retired$Networking_perc) #67.08%
mean(retired$Other_perc) #18.85%

retired_AIBS <- subset(AIBS, membership_type == "retired")
mean(retired_AIBS$Learning_perc) #23.33%
mean(retired_AIBS$Publishing_perc) #47.22%
mean(retired_AIBS$Networking_perc) #67.62%
mean(retired_AIBS$Other_perc) #6.67%

#look at some specific questions with just these three membership types
regular$memType_simple <- "regular"
trainee$memType_simple <- "trainee"
ECR$memType_simple <- "early career"
retired$memType_simple <- "retired"
memFee_simple <- rbind(regular, trainee, ECR, retired)

regular_AIBS$memType_simple <- "regular"
trainee_AIBS$memType_simple <- "trainee"
ECR_AIBS$memType_simple <- "early career"
retired_AIBS$memType_simple <- "retired"
AIBS_simple <- rbind(regular_AIBS, trainee_AIBS, ECR_AIBS, retired_AIBS)

#all models include regular as the intercept
memFee_simple$memType_simple <- as.factor(memFee_simple$memType_simple)
memFee_simple$memType_simple <- relevel(memFee_simple$memType_simple, ref = "regular")

AIBS_simple$memType_simple <- as.factor(AIBS_simple$memType_simple)
AIBS_simple$memType_simple <- relevel(AIBS_simple$memType_simple, ref = "regular")

#are trainees significantly more likely to get access to mentoring programs within their society? - YES, but ECR does not
summary(lme(Networking.and.career.advancement_mentorship.program ~ memType_simple, random= ~1|Society, data=memFee_simple))
#are trainees significantly more likely to get access to job boards within their society? - NO
summary(lme(Networking.and.career.advancement_job.board.access ~ memType_simple, random= ~1|Society, data=memFee_simple))
#are regular members significantly more likely to get access to member directories within their society? - YES, TRAINEES HAVE SIG LESS ACCESS but not ECR
summary(lme(Networking.and.career.advancement_membership.directory ~ memType_simple, random= ~1|Society, data=memFee_simple))
#are regular members significantly more likely to get access to leadership within their society? - YES, TRAINEES HAVE SIG LESS ACCESS
summary(lme(Networking.and.career.advancement_society.leadership.eligible ~ memType_simple, random= ~1|Society, data=memFee_simple))
#are regular members significantly more likely to get access to publications within their society? - YES, MORE THAN TRAINEES AND RETIRED but not ECR
summary(lme(Periodicals.and.Publishing_publishing.benefits ~ memType_simple, random= ~1|Society, data=memFee_simple))
#are retired members able to access voting and leadership equally with regular and trainee members within their society? - YES FOR LEADERSHIP (see above), YES FOR VOTING
#trainees are significantly less likely to vote AND hold leadership
#ECRs also look like retired and regular
summary(lme(Networking.and.career.advancement_voting.eligible ~ memType_simple, random= ~1|Society, data=memFee_simple))

#AIBS results - most of this is likely due to low statistical power
#are trainees significantly more likely to get access to mentoring programs within their society? - NO
summary(lme(Networking.and.career.advancement_mentorship.program ~ memType_simple, random= ~1|Society, data=AIBS_simple))
#are trainees significantly more likely to get access to job boards within their society? - NOT SUFFICIENT DATA
summary(lme(Networking.and.career.advancement_job.board.access ~ memType_simple, random= ~1|Society, data=AIBS_simple))
#are regular members significantly more likely to get access to member directories within their society? - NOT SUFFICIENT DATA
summary(lme(Networking.and.career.advancement_membership.directory ~ memType_simple, random= ~1|Society, data=AIBS_simple))
#are regular members significantly more likely to get access to leadership within their society? - NO
summary(lme(Networking.and.career.advancement_society.leadership.eligible ~ memType_simple, random= ~1|Society, data=AIBS_simple))
#are regular members significantly more likely to get access to publications within their society? - NO
summary(lme(Periodicals.and.Publishing_publishing.benefits ~ memType_simple, random= ~1|Society, data=AIBS_simple))
#are retired members able to access voting and leadership equally with regular and trainee members within their society? - YES
summary(lme(Networking.and.career.advancement_voting.eligible ~ memType_simple, random= ~1|Society, data=AIBS_simple))


####conference details####
#details about conferences
regular_noReps <- distinct(regular, Society, .keep_all = TRUE)
mean(regular_noReps$annual.meeting_duration_days) #4.23
sd(regular_noReps$annual.meeting_duration_days) #0.98
table(regular_noReps$annual.meeting_meals)
table(regular_noReps$annual.meeting_location)

regular_AIBS_noReps <- distinct(regular_AIBS, Society, .keep_all = TRUE)
mean(regular_AIBS_noReps$annual.meeting_duration_days) #4.88
sd(regular_AIBS_noReps$annual.meeting_duration_days) #0.89
table(regular_AIBS_noReps$annual.meeting_meals)
table(regular_AIBS_noReps$annual.meeting_location)

#what is the scope of discount that societies offer for members - compares non-members and regulars
discountedReg <- memFee %>%
  group_by(Society, membership_type) %>%
  summarise(avg_fee = mean(annual.meeting_registration.fee, na.rm = TRUE)) %>%
  pivot_wider(names_from = membership_type, values_from = avg_fee) %>%
  mutate(discount = `non-member` - regular,
         discount_pct = (discount / `non-member`) * 100)
#4 societies don't offer a discount
#4 societies don't offer a non-member registration
max(na.omit(discountedReg$discount)) #$825 - American Association of Physicists in Medicine
max(na.omit(discountedReg$discount_pct)) #74.62% - International Studies Association
mean(na.omit(discountedReg$discount)) #$222.41
mean(na.omit(discountedReg$discount_pct)) #25.03%
sd(na.omit(discountedReg$discount)) #151.70


discountedReg_AIBS <- AIBS %>%
  group_by(Society, membership_type) %>%
  summarise(avg_fee = mean(annual.meeting_registration.fee, na.rm = TRUE)) %>%
  pivot_wider(names_from = membership_type, values_from = avg_fee) %>%
  mutate(discount = `non-member` - regular,
         discount_pct = (discount / `non-member`) * 100)
max(na.omit(discountedReg_AIBS$discount)) #$280 - Ecological Society of America
max(na.omit(discountedReg_AIBS$discount_pct)) #29.47% - Ecological Society of America
mean(na.omit(discountedReg_AIBS$discount)) #$184
mean(na.omit(discountedReg_AIBS$discount_pct)) #21.83%
sd(na.omit(discountedReg_AIBS$discount)) #61.62

#is it still a discount with the cost of membership?
discountedReg_wMem <- memFee %>%
  group_by(Society, membership_type) %>%
  summarise(
    avg_registration_fee = mean(annual.meeting_registration.fee, na.rm = TRUE),
    avg_membership_fee = mean(membership_fee, na.rm = TRUE)
  ) %>%
  pivot_wider(
    names_from = membership_type,
    values_from = c(avg_registration_fee, avg_membership_fee)
  ) %>%
  mutate(
    non_member_total = `avg_registration_fee_non-member`,
    regular_total = `avg_registration_fee_regular` + `avg_membership_fee_regular`,
    total_discount = non_member_total - regular_total,
    total_discount_pct = (total_discount / non_member_total) * 100,
    is_discounted = regular_total < non_member_total
  )
#make -Inf NA
discountedReg_wMem[discountedReg_wMem == -Inf] <- NA

min(na.omit(discountedReg_wMem$total_discount)) # -$450 - American Alpine Club
min(na.omit(discountedReg_wMem$total_discount_pct)) # -183% - Society for Experimental Biology and Medicine
max(na.omit(discountedReg_wMem$total_discount)) #$576 - International Studies Association
max(na.omit(discountedReg_wMem$total_discount_pct)) #55.38% - International Studies Association
mean(na.omit(discountedReg_wMem$total_discount)) #$60.11
mean(na.omit(discountedReg_wMem$total_discount_pct)) #0.79%
median(na.omit(discountedReg_wMem$total_discount_pct)) #5.59%
median(na.omit(discountedReg_wMem$total_discount)) #50

#AIBS
discountedReg_AIBS_wMem <- AIBS %>%
  group_by(Society, membership_type) %>%
  summarise(
    avg_registration_fee = mean(annual.meeting_registration.fee, na.rm = TRUE),
    avg_membership_fee = mean(membership_fee, na.rm = TRUE)
  ) %>%
  pivot_wider(
    names_from = membership_type,
    values_from = c(avg_registration_fee, avg_membership_fee)
  ) %>%
  mutate(
    non_member_total = `avg_registration_fee_non-member`,
    regular_total = `avg_registration_fee_regular` + `avg_membership_fee_regular`,
    total_discount = non_member_total - regular_total,
    total_discount_pct = (total_discount / non_member_total) * 100,
    is_discounted = regular_total < non_member_total
  )
#make -Inf NA
discountedReg_AIBS_wMem[discountedReg_AIBS_wMem == -Inf] <- NA

min(na.omit(discountedReg_AIBS_wMem$total_discount)) # -$40 - Mycological Society of America
min(na.omit(discountedReg_AIBS_wMem$total_discount_pct)) # -7.62% - Mycological Society of America
max(na.omit(discountedReg_AIBS_wMem$total_discount)) #$140 - Paleontological Society
max(na.omit(discountedReg_AIBS_wMem$total_discount_pct)) #15.73%  - Paleontological Society
mean(na.omit(discountedReg_AIBS_wMem$total_discount)) #$80.44
mean(na.omit(discountedReg_AIBS_wMem$total_discount_pct)) #9.43%
median(na.omit(discountedReg_AIBS_wMem$total_discount_pct)) #11.37%
median(na.omit(discountedReg_AIBS_wMem$total_discount)) #90



#does registration cost vary with meal coverage
ggplot(memFee, aes(x = as.factor(annual.meeting_meals), y = annual.meeting_registration.fee)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
summary(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_meals), data=memFee))
TukeyHSD(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_meals), data=memFee))

summary(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_meals), data=AIBS))
TukeyHSD(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_meals), data=AIBS))

#does registration cost vary with venue
ggplot(memFee, aes(x = annual.meeting_location, y = annual.meeting_registration.fee)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
summary(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=memFee)) 
TukeyHSD(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=memFee))

summary(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=AIBS)) 
TukeyHSD(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=AIBS))

####subset dataset####

#how does cost of annual meeting scale with size of society
sizeStaffSubset$Society.Size <- as.numeric(sizeStaffSubset$Society.Size)
ggplot(sizeStaffSubset, aes(x=Society.Size, y=annual.meeting_registration.fee)) +
  geom_point() +
  theme_bw()
summary(aov(annual.meeting_registration.fee ~ Society.Size, data=sizeStaffSubset)) #significant positive relationship

sizeStaffSubset_AIBS$Society.Size <- as.numeric(sizeStaffSubset_AIBS$Society.Size)
ggplot(sizeStaffSubset_AIBS, aes(x=Society.Size, y=annual.meeting_registration.fee)) +
  geom_point() +
  theme_bw()
summary(aov(annual.meeting_registration.fee ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS

#how does the number of benefits scale with size of society
ggplot(sizeStaffSubset, aes(x=Society.Size, y=allBen_perc)) +
  geom_point() +
  theme_bw()
summary(aov(allBen_perc ~ Society.Size, data=sizeStaffSubset)) #significant positive relationship

ggplot(sizeStaffSubset_AIBS, aes(x=Society.Size, y=allBen_perc)) +
  geom_point() +
  theme_bw()
summary(aov(allBen_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS

#membership fee
ggplot(sizeStaffSubset, aes(x=Society.Size, y=membership_fee)) +
  geom_point() +
  theme_bw()
summary(aov(membership_fee ~ Society.Size, data=sizeStaffSubset)) #not significant

ggplot(sizeStaffSubset_AIBS, aes(x=Society.Size, y=membership_fee)) +
  geom_point() +
  theme_bw()
summary(aov(membership_fee ~ Society.Size, data=sizeStaffSubset_AIBS)) #not significant

ggplot(sizeStaffSubset, aes(x = annual.meeting_location, y = annual.meeting_registration.fee)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
summary(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=sizeStaffSubset)) #significant - weird though because the posthoc shows nothing and this was NS before the data update 30Jun25
TukeyHSD(aov(annual.meeting_registration.fee ~ as.factor(annual.meeting_location), data=sizeStaffSubset)) #none are sig
summary(glm(annual.meeting_registration.fee ~ as.factor(annual.meeting_location) * as.numeric(Society.Size), data=sizeStaffSubset)) #society size is significant



#are bigger societies more likely to offer more benefits?
sizeStaffSubset$Society.Size <- as.numeric(sizeStaffSubset$Society.Size) 

min(na.omit(sizeStaffSubset$Society.Size)) #125
max(na.omit(sizeStaffSubset$Society.Size)) #68000
mean(na.omit(sizeStaffSubset$Society.Size)) #8404.06
sd(na.omit(sizeStaffSubset$Society.Size)) #13351.95

min(na.omit(sizeStaffSubset_AIBS$Society.Size)) #800
max(na.omit(sizeStaffSubset_AIBS$Society.Size)) #8000
mean(na.omit(sizeStaffSubset_AIBS$Society.Size)) #2813.44
sd(na.omit(sizeStaffSubset_AIBS$Society.Size)) #2183.79

summary(aov(allBen_perc ~ Society.Size, data=sizeStaffSubset)) #sig
summary(aov(Learning_perc ~ Society.Size, data=sizeStaffSubset)) #NS
summary(aov(Publishing_perc ~ Society.Size, data=sizeStaffSubset)) #NS
summary(aov(Networking_perc ~ Society.Size, data=sizeStaffSubset)) #NS
summary(aov(Other_perc ~ Society.Size, data=sizeStaffSubset)) #sig

summary(aov(allBen_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS
summary(aov(Learning_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS
summary(aov(Publishing_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS
summary(aov(Networking_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS
summary(aov(Other_perc ~ Society.Size, data=sizeStaffSubset_AIBS)) #NS
