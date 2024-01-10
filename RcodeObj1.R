#########Code for fine scale measurements#########
library(tidyverse)
library(warbleR)
library(Rraven)
library(dplyr)
library(soundgen)

###importing selections from raven##
main <-imp_raven(warbler.format = T,  all.data = TRUE, files = NULL,
                 only.spectro.view = TRUE, recursive = FALSE, name.from.file = FALSE, 
                 ext.case = NULL, freq.cols = TRUE, waveform = FALSE, parallel = 1, pb = TRUE, 
                 unread = FALSE, rm.dup = FALSE,  sound.file.col = NULL)
notemain<-subset(main, main$comp != "alarmcall" & main$comp !="alarmcall " & main$`Begin File` !="up_e21_e21p2_2_raw.wav")
summary(notemain)

##########replacing mistypes###
unique(notemain$comp)
notemain$comp[notemain$comp == "sy"] <- "syl"
notemain$comp[notemain$comp == "syl "] <- "syl"
notemain$comp[notemain$comp == "syl  "] <- "syl"
notemain$comp[notemain$comp == "syL"] <- "syl"
notemain$comp[notemain$comp == "trill  "] <- "trill"
notemain$comp[notemain$comp == "trill "] <- "trill"
notemain$comp[notemain$comp == "trill trill "] <- "trill"
notemain$comp[notemain$comp == "intro "] <- "intro"
notemain$comp[notemain$comp == "intro  "] <- "intro"
notemain$comp[notemain$comp == " intro "] <- "intro"
notemain$comp[notemain$comp == "intrp"] <- "intro"

#1###extracting acoustic measurements####
##note level data###
which(startsWith(notemain$`Begin File`, "up_e21_e21p1_edt.wav"))


notemain1 <- slice(notemain, -c(5442:5444))   ##removing the last three notes from up_e21_e21p1_edt to reduce the duration from 21sec to 20 sec.warbleR does not allow DTW or SPCC for songs above 20 secs###
colnames(notemain1)
notemain1 <- notemain1[-14]
names(notemain1)[14]<-"sound.files"

#1.1###notelevel data####
spec.param<- spectro_analysis(notemain1, bp = c(0,20), wl = 512, wl.freq = 512, threshold = 10,
                              parallel = 2, fast = TRUE, pb = TRUE, ovlp = 70,
                              wn = "hanning", fsmooth = 0.1, harmonicity = F, nharmonics = 2)

colnames(spec.param)



note.param <- cbind(notemain1,spec.param)
colnames(note.param)
names(note.param)[14]<- "sing.event"
names(note.param)[17]<- "indiv"


#1.1###duet level data###
song_feat <- song_param(note.param, song_colm = "sing.event", elm_colm = "comp", sd = F)

coordat <- test_coordination(note.param, iterations = 1000, ovlp.method = "count",
                            randomization = "keep.gaps", less.than.chance = TRUE, parallel = 1, pb = TRUE, 
                            rm.incomp = FALSE, cutoff = 2, rm.solo = FALSE)
`#cord_graph<- plot_coordination(note.param, only.coor = FALSE, ovlp = TRUE, xl = 1, res= 300, it = "jpeg", 
 #                              img = F, tlim = NULL, pb = TRUE)

duet.param<- cbind(song_feat,coordat)
colnames(duet.param)
duet.param<-duet.param[-7] ##removing duplicate column. 
pair <- read.csv("pair_info.csv")
colnames(pair)
duet.param.1<-left_join(duet.param,pair, by = "sound.files")
which(startsWith(duet.param.1$sound.files, "har_r7_r7g1_edt.wav")) ##har_r7_r7g1_edt.wav wrongly added recordings removal
duet.param.1 <- duet.param.1[-131, ]


# Group the data by "Pair.no." and count the unique "sound.files" within each group
pair_count <- duet.param.1 %>%
  group_by(Pair.no.) %>%
  summarise(unique_sound_files = n_distinct(sound.files))

# Filter for pairs with only one unique sound file
pairs_with_one_sound_file <- pair_count %>%
  filter(unique_sound_files == 1)

# Count how many pairs have only one sound file
num_pairs_with_one_sound_file <- nrow(pairs_with_one_sound_file)

# Print the result
cat("Number of 'Pair.no.' with only one 'sound.file':", num_pairs_with_one_sound_file, "\n")


###PCA at duet level
#pca.pair <- prcomp(~freq.Q25+freq.Q75+freq.IQR+entropy+sfm+meandom+mindom+maxdom+dfrange+dfslope+modindx+meanpeakf+num.elms+elm.duration+song.duration+song.rate+gap.duration+obs.ovlp+coor.score, data = duet.param.1, scale = T)
#summary(pca.pair)
#pca.pair$rotation
#duet.param.2<- left_join(table, duet.param.1, by ="Pair.no.")
#pca.multi <- prcomp(~freq.Q25+freq.Q75+freq.IQR+entropy+sfm+meandom+dfrange+dfslope+modindx+meanpeakf+num.elms+elm.duration+song.duration+song.rate+gap.duration+obs.ovlp+coor.score, data = duet.param.2, scale = T)
#summary(pca.multi)
#summary(aov(pca.multi$x[,]~duet.param.2$Pair.no.))


###########Pair level mean data#########
pair.param <- duet.param.1 %>% group_by(Pair.no.) %>%  
  summarise(lat = first(latitude),long = first(longitude),notes=mean(num.elms),
            note.duration=mean(elm.duration),freq.25=mean(freq.Q25),freq.75=mean(freq.Q75),
            bandwidth.50 = mean(freq.IQR), entropy=mean(entropy),
            flatness=mean(sfm), minimum.freq=mean(mindom), max.freq. = mean(maxdom),
            bandwidth = mean(dfrange),dom.slope=mean(dfslope),mod.index = mean(modindx),
            duet.duration = mean(song.duration), state = first(State), district = first(district),
            grid = first(grid), overlap=mean(obs.ovlp),coordination=mean(coor.score), p.value = min(p.value),
            random.ovlp= mean(mean.random.ovlp), tempo = mean(song.rate), latency = mean(gap.duration)
            )

pair.param <- pair.param[!is.na(pair.param$Pair.no.), ]


colnames(pair.param)
x<- pair.param[,-c(1,2,3,17,18,19)]
str(x)
xn<-scale(x)
correlation<- cor(xn)
qgraph::qgraph(correlation, layout = "spring")

###plotting coordintion
jpeg(filename = "pair_coordination_pvalue.jpeg",height = 3200, width = 3600,units = "px",res = 600)
library(viridis)
# Define color-blind-friendly palette for each unique State
state_palette <- viridis_pal(option = "D")(length(unique(duet.param.1$State)))

# Create ggplot
ggplot(pair.param, aes(x = coordination, y = p.value, color = state)) +
  geom_point(shape = 16, size = 3, alpha = 0.5) +
  scale_color_manual(values = setNames(state_palette, levels(pair.param$state))) +
  labs(x = "Coordination score", y = "p-value") +
  theme_minimal() +  # Adjust the theme as needed
  geom_hline(yintercept = c(0.05, 0.95), linetype = "dashed", color = "#D55E00") +
  geom_vline(xintercept = quantile(pair.param$coordination, c(0.25, 0.5, 0.75)), linetype = "dashed", color = "#0072B2") +
  theme(legend.position = "right") +
  guides(color = guide_legend(title = "State"))

dev.off()

#plot(pair.param$coordination,pair.param$p.value, xlab = "Coordination",ylab = "p-value")
#abline(v=quantile(pair.param$coordination,c(0.25,0.5,0.75)),col = "#0072B2", lty = 3)
#abline(h=c(0.025,0.975), col = "red", lty = 2)
#dev.off()

##plotting randomization results
dens <- density(pair.param$p.value)
df <- data.frame(x=dens$x, y=dens$y)
probs <- c(0.05, 0.25, 0.5, 0.75, 0.95)
quantiles <- quantile(pair.param$p.value, prob=probs)
df$quant <- factor(findInterval(df$x,quantiles))
ggplot(df, aes(x,y)) + geom_line() + geom_ribbon(aes(ymin=0, ymax=y, fill=quant)) + scale_x_continuous(breaks=quantiles) + scale_fill_brewer(guide="none")

duet.param.1 %>% ggplot(aes(coor.score,p.value))+geom_point()+ stat_quantile(quantiles = c(0.05,0.95))

###corrplot and clusters
corrplot::corrplot(correlation,method="circle",order="hclust", tl.cex=0.7, cl.cex=0.5, tl.col="black", addrect=8)

library(klaR)
res.hc<- corclust(xn, cl = NULL, method = "average")
cvtree.hc<- cvtree(res.hc, k = 5)
xtractvars(cvtree.hc, xn, thres = 0.4)
plot(res.hc, type="cladogram", cex = 4, label.offset = 1)
plot(res.hc,rotate = F)  ####cluster selection from here

library(ggdendro)
ggdendrogram(res.hc$cluster.numerics, rotate = T, theme_dendro = T,segments = T)
ggsave(
  "clusterall.tiff",
  plot = last_plot(),
  width = 2000,
  height = 5600,
  units = "px",
  dpi = 800,
)
dev.off()



##building heatmap of correlations
str(pair.param)
palette = colorRampPalette(c("green", "white", "blue")) (20)
heatmap(x = correlation, col = palette, symm = T, Rowv = NULL)


########running Linear Mixed Eeefects model########

####domband###
shapiro.test((duet.param.1$dfrange))
bestNormalize::boxcox(duet.param.1$dfrange)
e1071::skewness(duet.param.1$dfrange)
e1071::kurtosis(duet.param.1$dfrange)
library(simr)
library(emmeans)
library(lme4)
library(sjPlot)
library(bestNormalize)
bctran <- make.tran("boxcox", 0.18)
dom.band <- lme4::lmer(bctran$linkfun(dfrange) ~ State + (1|Pair.no.), data = duet.param.1)
ref_grid(dom.band)
summary(dom.band)
plot_model(dom.band, type = "diag")
plot_model(dom.band, type = "pred")

# Obtain back-transformed LS means:    
em_band <- emmeans(dom.band, ~ State, type = "response")

em_band2 = update(em_band,tran=make.tran('boxcox', p = 0.18))
band <- as.data.frame(em_band2)
emmeans(em_band2, "State")
bandef<- as.data.frame(emmeans::eff_size(em_band2, sigma = sigma(dom.band), edf = df.residual(dom.band)))
bandp<- contrast(regrid(em_band), method = "revpairwise", simple = "each", combine = TRUE,
                 adjust = "none") %>% summary(infer = TRUE)
plotband<-plot(em_band2,comparisons = F, alpha = 0.05, horizontal=F,xlab="",
               color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                 axis.text.x=element_blank(),
                                                 axis.ticks.x=element_blank(),
                                                 axis.text.y = element_text(size = 14),
                                                 panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.2))
#plotband$layers[[3]]$aes_params$size=0.20
#plotband$layers[[4]]$aes_params$size =0.20#USe this to change arrow size if needed

contrast(regrid(em_band2))
performance::r2_nakagawa(dom.band, by_group = FALSE, tolerance = 1e-05)



####minimum frequency###
library(bestNormalize)
shapiro.test(log(duet.param.1$mindom))
bestNormalize::boxcox(duet.param.1$mindom)

bctranmf <- make.tran("boxcox", 1.44)
min.freq <- lme4::lmer(bctranmf$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.1)
ref_grid(min.freq)
summary(min.freq)
plot_model(min.freq, type = "diag")
plot_model(min.freq, type = "pred")
#powerSim(min.freq)
performance::r2_nakagawa(min.freq, by_group = FALSE, tolerance = 1e-05)
# Obtain back-transformed LS means:    
em_mf <- emmeans(min.freq, ~ State, type = "response")

em_mf2 = update(em_mf,tran=make.tran('boxcox', p = 1.44))
minfreq <- as.data.frame(em_mf2)
minfreqef<- as.data.frame(emmeans::eff_size(em_mf, sigma = sigma(min.freq), edf = df.residual(min.freq)))
pairs(em_mf2)
plot.minf<- plot(em_mf2,comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))
############spectral flatness####
bestNormalize::boxcox(duet.param.1$sfm)
shapiro.test((duet.param.1$sfm))
bctransfm <- make.tran("boxcox", 0.68)
sfm <- lme4::lmer(bctransfm$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.1)
#rsfm<-robustlmm::rlmer(sfm ~ State + (1|Pair.no.), data = duet.param.1)
ref_grid(sfm)
summary(sfm)
em_sfm <- emmeans(sfm, ~ State, type = "response")
plot_model(sfm, type = "diag")
plot_model(sfm, type = "pred")
#powerSim(sfm)
# Obtain back-transformed LS means:    
em_sfm <- emmeans(sfm, ~ State, type = "response")
em_sfm2 = update(em_sfm,tran=make.tran('boxcox', p = 0.68))
sf <- as.data.frame(em_sfm2)
sfef<- as.data.frame(emmeans::eff_size(em_sfm2, sigma = sigma(sfm), edf = df.residual(sfm)))
pairs(em_sfm2)
performance::r2_nakagawa(sfm, by_group = FALSE, tolerance = 1e-05)
plot.sfm<-plot(em_sfm2,comparisons = F, alpha = 0.05, horizontal=F,xlab="",
               color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                    axis.text.x=element_blank(),
                                                    axis.ticks.x=element_blank(),
                                                    axis.text.y = element_text(size = 14),
                                                    panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,1,by = 0.05))

############duration####
bestNormalize::bestNormalize(duet.param.1$song.duration)
shapiro.test(log(duet.param.1$song.duration))
dur <- lme4::lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.1)
ref_grid(dur)
summary(dur)
sjPlot::plot_model(dur, type = "diag")
sjPlot::plot_model(dur, type = "pred")
powerSim(dur)
performance::r2_nakagawa(dur, by_group = FALSE, tolerance = 1e-05)
# Obtain back-transformed LS means:    
em_dur <- emmeans(dur, ~ State, type = "response")
duration <- as.data.frame(em_dur)
durationef<- as.data.frame(emmeans::eff_size(em_dur, sigma = sigma(dur), edf = df.residual(dur)))
pairs(em_dur)
plot.dur<-plot(em_dur, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
               color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                    axis.text.x=element_blank(),
                                                    axis.ticks.x=element_blank(),
                                                    axis.text.y = element_text(size = 14),
                                                    panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,10, by = 1))


###checking reliability of coordination scores
cordat1<- subset(pair.param, pair.param$p.value>0.90)
summary(cordat1$coordination)
cordat<- subset(pair.param, pair.param$p.value<0.10)
summary(cordat$coordination)
cordat1.1<-subset(pair.param, pair.param$coordination > 0)
cordat1.2<-subset(pair.param, pair.param$coordination < 0)


##runningtests
shapiro.test(exp(duet.param.1$coor.score))
bestNormalize::bestNormalize(duet.param.1$coor.score)
hist(exp(duet.param.1$coor.score))
cor<- lme4::lmer(exp(coor.score) ~ State + (1|Pair.no.), data = duet.param.1)
summary(cor)  
performance::r2_nakagawa(cor, by_group = FALSE, tolerance = 1e-05)
sjPlot::plot_model(cor, type = "est")
sjPlot::plot_model(cor, type = "pred")
powercor<-simr::powerCurve(cor)
em_cor <- emmeans(cor,~State,type = "response")
coor <- as.data.frame(em_cor)
cooref <- as.data.frame(emmeans::eff_size(em_cor, sigma = sigma(cor), edf = df.residual(cor)))
corcom <- pairs(regrid(em_cor))
plot.cor<-plot(em_cor, comparisons = T, alpha = 0.05, horizontal=F,xlab="",ylab="",
               color=c("black","grey20",""))
plot(corcom)



########modulation indexn#####
shapiro.test((duet.param.1$modindx))
bestNormalize::bestNormalize(duet.param.1$modindx)
modindx<- lme4::lmer(log(modindx) ~ State + (1|Pair.no.), data = duet.param.1)
summary(modindx)  
performance::r2_nakagawa(modindx, by_group = FALSE, tolerance = 1e-05)
em_mod <- emmeans(modindx,~State,type = "response")
modul<-as.data.frame(em_mod)
modulef<- as.data.frame(emmeans::eff_size(em_mod, sigma = sigma(modindx), edf = df.residual(modindx)))
sjPlot::plot_model(modindx, type = "diag")
sjPlot::plot_model(modindx, type = "pred")

sjPlot::tab_model(modindx, p.kr = TRUE)
mmeans<- rbind(band,minfreq,duration,coor,sf,modul)
mmeansef<- rbind(bandef,minfreqef,durationef,cooref,sfef,modulef)
write.csv(mmeans, file = "marginalmeans.csv")
write.csv(mmeansef,file = "effectsizemain.csv")


#######summary table of main duet#######
sjPlot::tab_model(cor,dur,min.freq,sfm,dom.band,modindx,p.val = "kr")
##summarytable

library(table1)
x<-table1::table1(~ notes +  freq.25 +freq.75+ bandwidth.50+  entropy+ flatness+     
                    minimum.freq+ max.freq.+ bandwidth+ dom.slope+ mod.index+
                    note.duration+ duet.duration+ overlap+ coordination+ tempo+ latency
                  | state, data = pair.param, overall=T)
print(x)
stats.apply.rounding(x, digits = 2, format)

library(furniture)
library(knitr)

furniture::table1(note.param[c(42,43,40,38)],
                  splitby = ~note.param$comp,
                  test = TRUE,
                  na.rm = FALSE,
                  format_number = TRUE
) -> tab11

kable(tab11)


############extra: analysis using other non-significant varables###
#dfslope###############
bestNormalize::bestNormalize(duet.param.1$dfslope)
slope <- lmerTest::lmer(scale(dfslope) ~ State + (1|Pair.no.), data = duet.param.1)
summary(slope)
emslope <- emmeans(slope, ~ State, type = "response")
contrast(emslope, method = "eff")
sjPlot::plot_model(slope, type = "diag")
sjPlot::plot_model(slope, type = "pred")

###############gap duration
bestNormalize::bestNormalize(duet.param.1$gap.duration)
latency <- lmerTest::lmer(scale(gap.duration) ~ State + (1|Pair.no.), data = duet.param.1)
summary(latency)
em_gap<-emmeans(latency, ~ State, type = "response")
emmeans::eff_size(em_gap, sigma = sigma(latency), edf = df.residual(latency))
plot_model(sfm, type = "diag")
plot_model(sfm, type = "pred")


###################################
######Running discrimannt analysis##########
####################################

str(pair.param)
pair.param$state<-as.factor(pair.param$state)
dadf<- pair.param[c(17,10,11,13,16,21)] ##qda with limited variables
str(dadf)
lapply(dadf, class)
library(heplots)
dadf_scaled <- as.data.frame(scale(dadf[,c(2:6)]))
dadf_scaled<- cbind(dadf_scaled,dadf$state)
#check assumption for lda
boxM(dadf_scaled[,1:5],dadf_scaled$`dadf$state`)
#random partition
## 75% of the sample size
smp_size = floor(0.75 * nrow(dadf_scaled))
## set the seed to make your partition reproducible
set.seed(1337)
train_ind = sample(seq_len(nrow(dadf_scaled)), size = smp_size)
train = dadf_scaled[train_ind, ]
test = dadf_scaled[-train_ind, ]
#quadratic discriminant analysis
library(MASS)
pair.qda = qda(`dadf$state` ~ ., data = train)
summary(pair.qda)
predicted.qda = predict(pair.qda, newdata = test)
conf.mat<-table(test$`dadf$state`, predicted.qda$class, dnn = c('Actual Group','Predicted Group'))
conf.mat<- t.default(conf.mat)
# Model accuracy
mean(predicted.qda$class == test$`dadf$state`)

# Partition plots
library(klaR)
partimat(dadf_scaled[,1:5],dadf_scaled$`dadf$state`,data=test,method="qda",main="Partition Plots",plot.matrix = T, print.err = 0) 
library(psych)
cohen.kappa(conf.mat)

library(verification)
multi.cont(conf.mat, baseline = NULL)

library(klaR)
partimat(pair.param[c(10,11,13,15,16,21,23)],pair.param$state,data=test_all,method="qda",main="Partition Plots") 




#########
######qda using more variables did not improve accuracy#####
colnames(pair.param)
boxM(pair.param[c(10,11,13,15,16,21,23)],pair.param$state)
#random partition
## 75% of the sample size
smp_size = floor(0.75 * nrow(pair.param))
## set the seed to make your partition reproducible
set.seed(1337)
train_ind = sample(seq_len(nrow(pair.param)), size = smp_size)
train_all = pair.param[train_ind, ]
test_all = pair.param[-train_ind, ]
#quadratic discriminant analysis
library(MASS)
pair.all.qda = qda(state ~ flatness+minimum.freq+bandwidth+mod.index+duet.duration+coordination+latency, data = train_all)
predicted.qda.1 = predict(pair.all.qda, newdata = test_all)
conf.mat<-table(predicted.qda.1$class, test_all$state,dnn = c('Predicted Group','Actual Group'))
# Model accuracy
mean(predicted.qda.1$class == test_all$state)



####################
##variation between sexes##
#########################


#####PCA for female and male####
note.para.new <- note.param[-c(18,24)] ##removing unnecessary column##

unique(note.para.new$indiv)


which(startsWith(note.para.new$sound.files, "har_r7_r7g1_edt.wav"))

##removing the wrong entry of har_r7_r7g1_edt##
note.param.new <- slice(note.para.new, -c(4664:4697))

###subseting for different sexes
fdf<- filter(note.param.new,indiv == "f")

unique(fdf$comp)


###duet level properties
song_feat_f <- song_param(fdf, song_colm = "sound.files", elm_colm = "comp", sd = F)
colnames(song_feat_f)

###pair level data
duet.param.f <- left_join(song_feat_f,pair, by = "sound.files")
duet.param.f <- distinct(duet.param.f, sound.files, .keep_all = TRUE)

colnames(duet.param.f)
#######averaging for pair

pair.param.f<- duet.param.f %>% group_by(Pair.no.) %>% summarise(
  sound.files = first(sound.files),
  lat = mean(latitude),
  long = mean(longitude),
  state = first(State),
  district = first(district),
  grid = first(grid),
  notes = mean(num.elms),
  note.dur=mean(elm.duration),
  time.median = mean(time.median),
  time.Q25 = mean(time.Q25),
  time.Q75 = mean(time.Q75),
  time.IQR = mean(time.IQR),
  mean.freq=mean(meanfreq),
  sd= mean(sd),
  median.freq = mean(freq.median),
  freq.25=mean(freq.Q25),
  freq.75=mean(freq.Q75),
  bandwidth.50=mean(freq.IQR),
  dom.bandwidth=mean(dfrange), 
  skew=mean(skew),
  kurt = mean(kurt),
  entropy=mean(entropy),
  flatness=mean(sfm),
  dom.freq=mean(meandom),
  dom.slope=mean(dfslope),
  modindx=mean(modindx),
  min.dom=mean(mindom),
  max.dom=mean(maxdom),
  end.dom=mean(enddom),
  start.dom = mean(startdom),
  peak.freq=mean(meanpeakf),
  song.dur = mean(song.duration),
  tempo = mean(song.rate),
  gap = mean(gap.duration),
  )

pair.param.f <- pair.param.f[!is.na(pair.param.f$Pair.no.), ]



###############male analysis#########
###############################


mdf<- filter(note.param.new, indiv == "m")
unique(mdf$comp)
song_feat_m <- song_param(mdf, song_colm = "sound.files", elm_colm = "comp", sd = F)
colnames(song_feat_m)

###pair level data
duet.param.m <- left_join(song_feat_m,pair, by = "sound.files")
duet.param.m <- distinct(duet.param.m, sound.files, .keep_all = TRUE)

colnames(duet.param.m)

#######averaging for pair

pair.param.m<- duet.param.m %>% group_by(Pair.no.) %>% summarise(
  sound.files = first(sound.files),
  lat = mean(latitude),
  long = mean(longitude),
  state = first(State),
  district = first(district),
  grid = first(grid),
  notes = mean(num.elms),
  note.dur=mean(elm.duration),
  time.median = mean(time.median),
  time.Q25 = mean(time.Q25),
  time.Q75 = mean(time.Q75),
  time.IQR = mean(time.IQR),
  mean.freq=mean(meanfreq),
  sd= mean(sd),
  median.freq = mean(freq.median),
  freq.25=mean(freq.Q25),
  freq.75=mean(freq.Q75),
  bandwidth.50=mean(freq.IQR),
  dom.bandwidth=mean(dfrange), 
  skew=mean(skew),
  kurt = mean(kurt),
  entropy=mean(entropy),
  flatness=mean(sfm),
  dom.freq=mean(meandom),
  dom.slope=mean(dfslope),
  modindx=mean(modindx),
  min.dom=mean(mindom),
  max.dom=mean(maxdom),
  end.dom=mean(enddom),
  start.dom = mean(startdom),
  peak.freq=mean(meanpeakf),
  song.dur = mean(song.duration),
  tempo = mean(song.rate),
  gap = mean(gap.duration)
)

pair.param.m <- pair.param.m[!is.na(pair.param.m$Pair.no.), ]

####LME for male n female
###
##
library(tidyverse)
library(lme4)
library(lmerTest)
library(emmeans)
library(bestNormalize)
library(sjPlot)
library(simr)



#####flatness########
##female
bestNormalize::bestNormalize(duet.param.f$sfm)
bcsfmf <- make.tran("boxcox", 0.68)
sfm.f <- lmer(bcsfmf$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.f)
plot_model(sfm.f, type = "diag")
plot_model(sfm.f, type = "pred")
#powerSim(sfm.f)
# Obtain back-transformed LS means:    
em_sfmf <- emmeans(sfm.f, ~ State, type = "response")
em_sfmf2 = update(em_sfmf,tran=make.tran('boxcox', p = 0.68))
plot.sfmf<- plot(em_sfmf2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,0.5,by = 0.05))
summary(em_sfmf2)
emmeans::eff_size(em_sfmf2, sigma = sigma(sfm.f), edf = df.residual(sfm.f))
contrast(em_sfmf2)

##male
bestNormalize::boxcox(duet.param.m$sfm)
bcsfmf <- make.tran("boxcox", 0.68)
sfm.m <- lmer(bcsfmf$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.m)
plot_model(sfm.m, type = "diag")
plot_model(sfm.m, type = "pred")
#powerSim(sfm.m)
# Obtain back-transformed LS means:    
em_sfmm <- emmeans(sfm.m, ~ State, type = "response")

em_sfmm2 = update(em_sfmm,tran=make.tran('boxcox', p = 0.68))
summary(em_sfmm2)
emmeans::eff_size(em_sfmm2, sigma = sigma(sfm.m), edf = df.residual(sfm.m))
pairs(em_sfmm2)
plot.sfmm<- plot(em_sfmm2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,0.5,by = 0.05))

####bandwidth###
##female
bestNormalize::boxcox(duet.param.f$dfrange)
bcbandf <- make.tran("boxcox", 0.23)
dom.band.f <- lmer(bcbandf$linkfun(dfrange) ~ State + (1|Pair.no.), data = duet.param.f)
plot_model(dom.band.f, type = "diag")
plot_model(dom.band.f, type = "pred")
#powerSim(dom.band.f)
# Obtain back-transformed LS means:    
em_bandf <- emmeans(dom.band.f, ~ State, type = "response")
em_bandf2 = update(em_bandf,tran=make.tran('boxcox', p = 0.23))
summary(em_bandf2)
emmeans::eff_size(em_bandf2, sigma = sigma(dom.band.f), edf = df.residual(dom.band.f))
plot.band.f<- plot(em_bandf2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                   color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                     axis.text.x=element_blank(),
                                                     axis.ticks.x=element_blank(),
                                                     axis.text.y = element_text(size = 14),
                                                     panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.3))


##male
bestNormalize::boxcox(duet.param.m$dfrange)
bcbandm <- make.tran("boxcox", 0.2)
dom.band.m <- lmer(bcbandm$linkfun(dfrange) ~ State + (1|Pair.no.), data = duet.param.m)
#plot_model(dom.band.m, type = "diag")
plot_model(dom.band.m, type = "pred")
#powerSim(dom.band.m)
# Obtain back-transformed LS means:    
em_bandm <- emmeans(dom.band.m, ~ State, type = "response")
em_bandm2 = update(em_bandm,tran=make.tran('boxcox', p = 0.2))
summary(em_bandm2)
emmeans::eff_size(em_bandm2, sigma = sigma(dom.band.m), edf = df.residual(dom.band.m))
pairs(em_bandm2)
plot.band.m<- plot(em_bandm2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                   color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                     axis.text.x=element_blank(),
                                                     axis.ticks.x=element_blank(),
                                                     axis.text.y = element_text(size = 14),
                                                     panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.3))


############duration####
##female
bestNormalize::bestNormalize(duet.param.f$song.duration)
dur.f <- lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.f)
ref_grid(dur.f)
summary(dur.f)
#sjPlot::plot_model(dur.f, type = "diag")
sjPlot::plot_model(dur.f, type = "pred")
#powerSim(dur.f)
# Obtain back-transformed LS means:    
em_durf <- emmeans(dur.f, ~ State, type = "response")
summary(em_durf)
emmeans::eff_size(em_durf, sigma = sigma(dur.f), edf = df.residual(dur.f))
pairs(em_durf)
contrast(em_durf)
plot.dur.f<- plot(em_durf, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.ticks.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,10, by = 1))

##male
bestNormalize::bestNormalize(duet.param.m$song.duration)
dur.m <- lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.m)
ref_grid(dur.m)
summary(dur.m)
#sjPlot::plot_model(dur.m, type = "diag")
sjPlot::plot_model(dur.m, type = "pred")
#powerSim(dur.m)
# Obtain back-transformed LS means:    
em_durm <- emmeans(dur.m, ~ State, type = "response")
summary(em_durm)
pairs(em_durm)
emmeans::eff_size(em_durm, sigma = sigma(dur.m), edf = df.residual(dur.m))
pairs(em_durm)
plot.dur.m<- plot(em_durm, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.ticks.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,10, by = 1))



#######minimum frequency######
##female
bestNormalize::boxcox(duet.param.f$mindom)

bcmff <- make.tran("boxcox", 1.33)
min.f <- lmer(bcmff$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.f)
ref_grid(min.f)
summary(min.f)
#plot_model(min.f, type = "diag")
plot_model(min.f, type = "pred")
#powerSim(min.f)
# Obtain back-transformed LS means:    
em_mff <- emmeans(min.f, ~ State, type = "response")

em_mff2 = update(em_mff,tran=make.tran('boxcox', p = 1.33))
summary(em_mff2)
emmeans::eff_size(em_mff2, sigma = sigma(min.f), edf = df.residual(min.f))
pairs(em_mff2)
plot.minf.f<-plot(em_mff2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))


##male
bestNormalize::boxcox(duet.param.m$mindom)

bcmfm <- make.tran("boxcox", 0.7)
min.m <- lmer(bcmfm$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.m)
ref_grid(min.m)
summary(min.m)
#plot_model(min.m, type = "diag")
plot_model(min.m, type = "pred")
powerSim(min.m)
# Obtain back-transformed LS means:    
em_mfm <- emmeans(min.m, ~ State, type = "response")

em_mfm2 = update(em_mfm,tran=make.tran('boxcox', p = 0.7))
summary(em_mfm2)
emmeans::eff_size(em_mfm2, sigma = sigma(min.m), edf = df.residual(min.m))
pairs(em_mfm2)
plot.minf.m<-plot(em_mfm2, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))


###summary table
sjPlot::tab_model(min.f,dom.band.f,dur.f,sfm.f, p.val = "kr")


########plotting male n fem notes
notemain1 %>% filter(sound.files=="up_e28_e28g1_edt.wav") %>%
  ggplot()+ 
  geom_segment(aes(x = start,xend = end, y = sex, yend = sex, col = sex),  lwd = 3)+
  facet_grid(sound.files~.)+ theme(text=element_text(size=50), legend.position="top",legend.text = element_text(size=45))

mf_duo <-notemain1 %>% filter(sound.files=="up_em5_em5p1_edt.wav") %>%
  ggplot()+scale_color_manual(values = c("#2F4F4F", "#778899"))+
  geom_segment(aes(x = start,xend = end, y = sex, yend = sex, color = sex),  lwd = 10)+
  facet_grid(sound.files~.)+ theme(text=element_text(size=6, family = "serif"), 
                                    legend.position="top",legend.text = element_text(size=5, family = "sans"),panel.border = element_blank(), panel.grid.major = element_blank(),
                                    panel.grid.minor = element_blank())
###"#E69F00", "#56B4E9"###color
##"#2F4F4F", "#778899"###grey

mf_duo+theme_minimal(
  base_size = 0,
  base_family = "serif")+xlim(0,13)+ theme(legend.position = "none")

ggsave(
  "MF_up_em5_em5p1_edt_bw.jpeg",
  plot = last_plot(),
  width = 13000,
  height = 1200,
  units = "px",
  dpi = 800,
)
dev.off()




#######################################
#######Section specific analysis#########
#######################################


#####introduction####
###################

intro.df<- filter(note.param.new, comp == "intro")
unique(intro.df$comp)
song_feat_intro <- song_param(intro.df, song_colm = "sound.files", elm_colm = "comp", sd = F)
colnames(song_feat_intro)
###pair level data
duet.param.intro <- left_join(song_feat_intro,pair, by = "sound.files")
duet.param.intro <- distinct(duet.param.intro, sound.files, .keep_all = TRUE)

colnames(duet.param.intro)
#######averaging for pair


pair.param.intro<- duet.param.intro %>% group_by(Pair.no.) %>% summarise(
  sound.files = first(sound.files),
  lat = mean(latitude),
  long = mean(longitude),
  state = first(State),
  district = first(district),
  grid = first(grid),
  notes = mean(num.elms),
  note.dur=mean(elm.duration),
  mean.freq=mean(meanfreq),
  freq.25=mean(freq.Q25),
  freq.75=mean(freq.Q75),
  bandwidth.50=mean(freq.IQR),
  bandwidth=mean(freq.range), 
  skew=mean(skew),
  entropy=mean(entropy),
  flatness=mean(sfm),
  minimum.freq=mean(mindom),
  d.slope=mean(dfslope),
  dom.range= mean(dfrange),
  modindx=mean(modindx),
  peak.freq=mean(meanpeakf),
  song.dur = mean(song.duration),
  tempo = mean(song.rate),
  gap = mean(gap.duration),
 
)

str(pair.param.intro)
pair.param.intro$state<-as.factor(pair.param.intro$state)
pair.param.intro$district<-as.factor(pair.param.intro$district)
pair.param.intro$grid<-as.factor(pair.param.intro$grid)

fit <- lm(pair.param.intro$notes~pair.param.intro$state)
summary(fit)
sjPlot::plot_model(fit, type = "eff")
ggplot(pair.param.intro, aes(x = state, y = notes)) + 
  geom_point() +
  stat_smooth(method = "lm", col = "red")


#################
####trill###########

trill.df<- filter(note.param.new, comp == "trill")
unique(trill.df$comp)
song_feat_trill <- song_param(trill.df, song_colm = "sound.files", elm_colm = "comp", sd = F)

###pair level data
duet.param.trill <- left_join(song_feat_trill,pair, by = "sound.files")
duet.param.trill <- distinct(duet.param.trill, sound.files, .keep_all = TRUE)

colnames(duet.param.trill)

#######averaging for pair


pair.param.trill<- duet.param.trill %>% group_by(Pair.no.) %>% summarise(
  sound.files = first(sound.files),
  lat = mean(latitude),
  long = mean(longitude),
  state = first(State),
  district = first(district),
  grid = first(grid),
  notes = mean(num.elms),
  note.dur=mean(elm.duration),
  mean.freq=mean(meanfreq),
  freq.25=mean(freq.Q25),
  freq.75=mean(freq.Q75),
  bandwidth.50=mean(freq.IQR),
  bandwidth=mean(freq.range), 
  skew=mean(skew),
  entropy=mean(entropy),
  flatness=mean(sfm),
  minimum.freq=mean(mindom),
  d.slope=mean(dfslope),
  dom.range= mean(dfrange),
  modindx=mean(modindx),
  peak.freq=mean(meanpeakf),
  song.dur = mean(song.duration),
  tempo = mean(song.rate),
  gap = mean(gap.duration)
)


str(pair.param.trill)
pair.param.trill$state<-as.factor(pair.param.trill$state)
pair.param.trill$district<-as.factor(pair.param.trill$district)
pair.param.trill$grid<-as.factor(pair.param.trill$grid)



###Syllabic part
##############


syl.df<- filter(note.param.new, comp == "syl")
unique(syl.df$comp)
song_feat_syl <- song_param(syl.df, song_colm = "sound.files", elm_colm = "comp", sd = F)
cord_syl <- test_coordination(syl.df, iterations = 1000, ovlp.method = "count",
                              randomization = "keep.gaps", less.than.chance = TRUE, parallel = 1, pb = TRUE, 
                              rm.incomp = FALSE, cutoff = 2, rm.solo = FALSE)
names(cord_syl)[1] <- "sound.files"
colnames(song_feat_syl)

###pair level data
library(dplyr)
duet.cord.syl <- left_join(song_feat_syl,cord_syl, by = "sound.files")
duet.param.syl <- left_join(duet.cord.syl,pair, by = "sound.files")
duet.param.syl <- distinct(duet.param.syl, sound.files, .keep_all = TRUE)

colnames(duet.param.syl)

#######averaging for pair

pair.param.syl<- duet.param.syl %>% group_by(Pair.no.) %>% summarise(
  sound.files = first(sound.files),
  lat = mean(latitude),
  long = mean(longitude),
  state = first(State),
  district = first(district),
  grid = first(grid),
  notes = mean(num.elms),
  note.dur=mean(elm.duration),
  mean.freq=mean(meanfreq),
  freq.25=mean(freq.Q25),
  freq.75=mean(freq.Q75),
  bandwidth.50=mean(freq.IQR),
  bandwidth=mean(freq.range), 
  skew=mean(skew),
  entropy=mean(entropy),
  flatness=mean(sfm),
  dom.freq=mean(meandom),
  d.slope=mean(dfslope),
  dom.range= mean(dfrange),
  modindx=mean(modindx),
  minimum.freq=mean(mindom),
  song.dur = mean(song.duration),
  tempo = mean(song.rate),
  gap = mean(gap.duration),
  coordination = mean(coor.score)
)

str(pair.param.syl)
pair.param.syl$state<-as.factor(pair.param.syl$state)
pair.param.syl$district<-as.factor(pair.param.syl$district)
pair.param.syl$grid<-as.factor(pair.param.syl$grid)



####Linear Mixed Effects models for components


####bandwidth###

##intro##
shapiro.test((duet.param.intro$dfrange))
bestNormalize::bestNormalize(duet.param.intro$dfrange)
bestNormalize::boxcox(duet.param.intro$dfrange)
bcinband <- make.tran("boxcox", 0.45)
dom.band.intro <- lmer(bcinband$linkfun(dfrange) ~ State + (1|Pair.no.), data = duet.param.intro)
ref_grid(dom.band.intro)
summary(dom.band.intro)
#plot_model(dom.band.intro, type = "diag")
plot_model(dom.band.intro, type = "pred")
#powerSim(dom.band.intro)
# Obtain back-transformed LS means:    
em_band.intro <- emmeans(dom.band.intro, ~ State, type = "response")

em_band2.intro = update(em_band.intro,tran=make.tran('boxcox', p = 0.45))
summary(em_band2.intro)
emmeans::eff_size(em_band2.intro, sigma = sigma(dom.band.intro), edf = df.residual(dom.band.intro))
plot.band.i<-plot(em_band2.intro, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                    axis.text.x=element_blank(),
                                                    axis.ticks.x=element_blank(),
                                                    axis.text.y = element_text(size = 14),
                                                    panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.4))


##trill##
shapiro.test((duet.param.trill$dfrange))
bestNormalize::bestNormalize(duet.param.trill$dfrange)
dom.band.trill <- lmer(log(dfrange) ~ State + (1|Pair.no.), data = duet.param.trill)
ref_grid(dom.band.trill)
summary(dom.band.trill)
#plot_model(dom.band.trill, type = "diag")
plot_model(dom.band.trill, type = "pred")
#powerSim(dom.band.trill)
# Obtain back-transformed LS means:    
em_band.trill <- emmeans(dom.band.trill, ~ State, type = "response")
summary(em_band.trill)
emmeans::eff_size(em_band.trill, sigma = sigma(dom.band.trill), edf = df.residual(dom.band.trill))
plot.band.t<-plot(em_band.trill, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                    axis.text.x=element_blank(),
                                                    axis.ticks.x=element_blank(),
                                                    axis.text.y = element_text(size = 14),
                                                    panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.5))
###########bandwidth and trill inverse relationship
ggplot(data = duet.param.trill, mapping = aes(x = dfrange, y = num.elms)) + 
  geom_point(mapping = aes(color = State), size = 3) + 
  geom_smooth(method = "lm")


##syl
shapiro.test((duet.param.syl$dfrange))
bestNormalize::bestNormalize(duet.param.syl$dfrange)
bestNormalize::boxcox(duet.param.syl$dfrange)
bc.syl.band <- make.tran("boxcox", 0.26)
dom.band.syl <- lmer(bc.syl.band$linkfun(dfrange) ~ State + (1|Pair.no.), data = duet.param.syl)
ref_grid(dom.band.syl)
summary(dom.band.syl)
#plot_model(dom.band.syl, type = "diag")
plot_model(dom.band.syl, type = "pred")
#powerSim(dom.band.syl)
# Obtain back-transformed LS means:    
em_band.syl <- emmeans(dom.band.syl, ~ State, type = "response")
em_band2.syl = update(em_band.syl,tran=make.tran('boxcox', p = 0.26))
summary(em_band2.syl)
emmeans::eff_size(em_band2.syl, sigma = sigma(dom.band.syl), edf = df.residual(dom.band.syl))
pairs(em_band2.syl)
contrast(regrid(em_band2.syl))
plot.band.s<-plot(em_band2.syl, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20"))+ theme(axis.title.x=element_blank(),
                                                    axis.text.x=element_blank(),
                                                    axis.ticks.x=element_blank(),
                                                    axis.text.y = element_text(size = 14),
                                                    panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks=seq(0,3,by=0.2))


#####flatness########
#intro
shapiro.test((duet.param.intro$sfm))
bestNormalize::bestNormalize(duet.param.intro$sfm)
bestNormalize::boxcox(duet.param.intro$sfm)
bc.intro.sfm <- make.tran("boxcox", 0.67)
sfm.intro <- lmer(bc.intro.sfm$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.intro)
ref_grid(sfm.intro)
summary(sfm.intro)
#plot_model(sfm.intro, type = "diag")
plot_model(sfm.intro, type = "pred")
#powerSim(sfm.intro)
# Obtain back-transformed LS means:    
em_sfm.intro <- emmeans(sfm.intro, ~ State, type = "response")

em_sfm2.intro = update(em_sfm.intro,tran=make.tran('boxcox', p = 0.67))
summary(em_sfm2.intro)
emmeans::eff_size(em_sfm2.intro, sigma = sigma(sfm.intro), edf = df.residual(sfm.intro))
plot.sfm.i<-plot(em_sfm2.intro, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,1,by = 0.05))



##trill
shapiro.test((duet.param.trill$sfm))
bestNormalize::bestNormalize(duet.param.trill$sfm)
bestNormalize::boxcox(duet.param.trill$sfm)
bc.trill.sfm <- make.tran("boxcox", 0.61)
sfm.trill <- lmer(bc.trill.sfm$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.trill)
ref_grid(sfm.trill)
summary(sfm.trill)
#plot_model(sfm.trill, type = "diag")
plot_model(sfm.trill, type = "pred")
#powerSim(sfm.trill)
# Obtain back-transformed LS means:    
em_sfm.trill <- emmeans(sfm.trill, ~ State, type = "response")

em_sfm2.trill = update(em_sfm.trill,tran=make.tran('boxcox', p = 0.61))
summary(em_sfm2.trill)
emmeans::eff_size(em_sfm2.trill, sigma = sigma(sfm.trill), edf = df.residual(sfm.trill))
plot.sfm.t<-plot(em_sfm2.trill, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,1,by = 0.05))


##syl
shapiro.test((duet.param.syl$sfm))
bestNormalize::bestNormalize(duet.param.syl$sfm)
bestNormalize::boxcox(duet.param.syl$sfm)
bc.syl.sfm <- make.tran("boxcox", 0.67)
sfm.syl <- lmer(bc.syl.sfm$linkfun(sfm) ~ State + (1|Pair.no.), data = duet.param.syl)
ref_grid(sfm.syl)
summary(sfm.syl)
#plot_model(sfm.syl, type = "diag")
plot_model(sfm.syl, type = "pred")
#powerSim(sfm.syl)
# Obtain back-transformed LS means:    
em_sfm.syl <- emmeans(sfm.syl, ~ State, type = "response")

em_sfm2.syl = update(em_sfm.syl,tran=make.tran('boxcox', p = 0.67))
summary(em_sfm2.syl)
emmeans::eff_size(em_sfm2.syl, sigma = sigma(sfm.syl), edf = df.residual(sfm.syl))
plot.sfm.s<-plot(em_sfm2.syl, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,1,by = 0.05))


############duration####
#intro
shapiro.test(log(duet.param.intro$song.duration))
bestNormalize::bestNormalize(duet.param.intro$song.duration)
dur.intro <- lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.intro)
ref_grid(dur.intro)
summary(dur.intro)
#plot_model(dur.intro, type = "diag")
plot_model(dur.intro, type = "pred")
#powerSim(dur.intro)
# Obtain back-transformed LS means:    
em_dur.intro <- emmeans(dur.intro, ~ State, type = "response")
summary(em_dur.intro)
emmeans::eff_size(em_dur.intro, sigma = sigma(dur.intro), edf = df.residual(dur.intro))
pairs(em_dur.intro)
plot.dur.i<-plot(em_dur.intro, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,5, by = 0.2))

#trill
shapiro.test(log(duet.param.trill$song.duration))
bestNormalize::bestNormalize(duet.param.trill$song.duration)
dur.trill <- lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.trill)
ref_grid(dur.trill)
summary(dur.trill)
#plot_model(dur.trill, type = "diag")
plot_model(dur.trill, type = "pred")
#powerSim(dur.trill)
# Obtain back-transformed LS means:    
em_dur.trill <- emmeans(dur.trill, ~ State, type = "response")
summary(em_dur.trill)
emmeans::eff_size(em_dur.trill, sigma = sigma(dur.trill), edf = df.residual(dur.trill))
pairs(regrid(em_dur.trill))
plot.dur.t<-plot(em_dur.trill, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,5, by = 0.2))

#syl
shapiro.test(log(duet.param.syl$song.duration))
bestNormalize::bestNormalize(duet.param.syl$song.duration)
dur.syl <- lmer(log(song.duration) ~ State + (1|Pair.no.), data = duet.param.syl)
ref_grid(dur.syl)
summary(dur.syl)
#plot_model(dur.syl, type = "diag")
plot_model(dur.syl, type = "pred")
#powerSim(dur.syl)
# Obtain back-transformed LS means:    
em_dur.syl <- emmeans(dur.syl, ~ State, type = "response")
summary(em_dur.syl)
emmeans::eff_size(em_dur.syl, sigma = sigma(dur.syl), edf = df.residual(dur.syl))
plot.dur.s<-plot(em_dur.syl, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                 color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                      axis.text.x=element_blank(),
                                                      axis.ticks.x=element_blank(),
                                                      axis.text.y = element_text(size = 14),
                                                      panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+scale_x_continuous(breaks = seq(0,10, by = 1))

########notes in intro
bestNormalize::bestNormalize(duet.param.intro$num.elms)
note.intro<- lmerTest::lmer((num.elms)~ State + (1|Pair.no.), data = duet.param.intro)
summary(note.intro)
emmeans(note.intro, ~ State, type = "response")
sjPlot::plot_model(note.intro, type = "pred")

#####coordination#####
shapiro.test(exp(duet.param.syl$coor.score))
cor.syl<- lmerTest::lmer(exp(coor.score) ~ State + (1|Pair.no.), data = duet.param.syl)
summary(cor.syl)
em_cor.syl <- emmeans(cor.syl, ~ State, type = "response")
summary(em_cor.syl)
emmeans::eff_size(em_cor.syl, sigma = sigma(cor.syl), edf = df.residual(cor.syl))

sjPlot::plot_model(cor.syl, type = "pred")


########for discussion: gap duration####
shapiro.test((duet.param.trill$gap.duration))
bestNormalize::yeojohnson(duet.param.trill$gap.duration)
gap.trill<- lmerTest::lmer((gap.duration) ~ State + (1|Pair.no.), data = duet.param.trill)
gap.intro<-lmerTest::lmer((gap.duration) ~ State + (1|Pair.no.), data = duet.param.intro)
summary(gap.trill)
summary(gap.intro)
ggplot(pair.param.trill, aes(state,gap)) + geom_boxplot() + geom_smooth(method = lm, se = TRUE) + geom_jitter(alpha = 0.2, color = "mediumblue") + labs(x = "",y = "")
emmeans(gap.trill, ~ State, type = "response")
emmeans(gap.intro, ~ State, type = "response")


############minimum frequency####
##intro
library(bestNormalize)
shapiro.test(log(duet.param.intro$mindom))
bestNormalize::boxcox(duet.param.intro$mindom)

bc.mf.intro <- make.tran("boxcox", 0.93)
min.freq.intro <- lmer(bc.mf.intro$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.intro)
ref_grid(min.freq.intro)
summary(min.freq.intro)
#plot_model(min.freq.intro, type = "diag")
plot_model(min.freq.intro, type = "pred")
#powerSim(min.freq.intro)
# Obtain back-transformed LS means:    
em_mf.intro <- emmeans(min.freq.intro, ~ State, type = "response")
em_mf2.intro = update(em_mf.intro,tran=make.tran('boxcox', p = 0.93))
summary(em_mf2.intro)
emmeans::eff_size(em_mf2.intro, sigma = sigma(min.freq.intro), edf = df.residual(min.freq.intro))
pairs(em_mf2.intro)
plot.minf.i<-plot(em_mf2.intro, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))
###trill
shapiro.test((duet.param.trill$mindom))
bestNormalize::boxcox(duet.param.trill$mindom)

bc.mf.trill <- make.tran("boxcox", 0.7)
min.freq.trill <- lmer(bc.mf.trill$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.trill)
ref_grid(min.freq.trill)
summary(min.freq.trill)
#plot_model(min.freq.trill, type = "diag")
plot_model(min.freq.trill, type = "pred")
#powerSim(min.freq.trill)
# Obtain back-transformed LS means:    
em_mf.trill <- emmeans(min.freq.trill, ~ State, type = "response")
em_mf2.trill = update(em_mf.trill,tran=make.tran('boxcox', p = 0.7))
summary(em_mf2.trill)
emmeans::eff_size(em_mf2.trill, sigma = sigma(min.freq.trill), edf = df.residual(min.freq.trill))
pairs(em_mf2.trill)
plot.minf.t<-plot(em_mf2.trill, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))
##syl
shapiro.test(log(duet.param.syl$mindom))
bestNormalize::boxcox(duet.param.syl$mindom)

bc.mf.syl <- make.tran("boxcox", 1.33)
min.freq.syl <- lmer(bc.mf.syl$linkfun(mindom) ~ State + (1|Pair.no.), data = duet.param.syl)
ref_grid(min.freq.syl)
summary(min.freq.syl)
#plot_model(min.freq.syl, type = "diag")
plot_model(min.freq.syl, type = "pred")
#powerSim(min.freq.syl)
# Obtain back-transformed LS means:    
em_mf.syl <- emmeans(min.freq.syl, ~ State, type = "response")
em_mf2.syl = update(em_mf.syl,tran=make.tran('boxcox', p = 1.33))
summary(em_mf2.syl)
emmeans::eff_size(em_mf2.syl, sigma = sigma(min.freq.syl), edf = df.residual(min.freq.syl))
pairs(em_mf2.syl)
plot.minf.s<-plot(em_mf2.syl, comparisons = F, alpha = 0.05, horizontal=F,xlab="",
                  color=c("black","grey20",""))+ theme(axis.title.x=element_blank(),
                                                       axis.text.x=element_blank(),
                                                       axis.text.y = element_text(size = 14),
                                                       panel.background = element_rect(fill = 'grey92', colour = 'grey80'))+ggplot2::scale_x_continuous(breaks = seq(0,1,by = 0.1))

##########plotting#########

# mult-dataset graphics

library(ggplot2)

p1 <- plot(em_mf2.intro) + labs(x = "")+ theme(text = element_text(size = 40)) 
p2 <- plot(em_sfm2.intro) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
p3 <- plot(em_dur.intro) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
p4 <- plot(em_band2.intro) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

q1 <- plot(em_mf2.trill) + labs(x = "")+ theme(text = element_text(size = 40)) 
q2 <- plot(em_sfm2.trill) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
q3 <- plot(em_dur.trill) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
q4 <- plot(em_band.trill) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

r1 <- plot(em_mf2.syl) + labs(x = "")+ theme(text = element_text(size = 40)) 
r2 <- plot(em_sfm2.syl) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
r3 <- plot(em_dur.syl) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
r4 <- plot(em_band2.syl) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

s1 <- plot(em_mf2) + labs(x = "")+ theme(text = element_text(size = 40)) 
s2 <- plot(em_sfm2) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
s3 <- plot(em_dur) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
s4 <- plot(em_band2) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

t1 <- plot(em_mff2) + labs(x = "")+ theme(text = element_text(size = 40)) 
t2 <- plot(em_sfmf2) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
t3 <- plot(em_durf) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
t4 <- plot(em_bandf2) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

u1 <- plot(em_mfm2) + labs(x = "")+ theme(text = element_text(size = 40)) 
u2 <- plot(em_sfmm2) + labs(x = "", y = "") + theme(text = element_text(size = 40), axis.text.y = element_blank())
u3 <- plot(em_durm) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 
u4 <- plot(em_bandm2) + labs(x = "", y = "")+ theme(text = element_text(size = 40), axis.text.y = element_blank()) 

library(ggpubr)
ggarrange(s1,s2,s3,s4,p1,p2,p3,p4,q1,q2,q3,q4,r1,r2,r3,r4,t1,t2,t3,t4,u1,u2,u3,u4,
          labels = "",          
          ncol = 4, nrow = 6)

sjPlot::tab_model(dur.intro,min.intro,sfm.intro,dom.band.intro, dur.trill, min.trill,
                  sfm.trill,dom.band.trill,dur.syl,min.syl,sfm.syl, dom.band.syl, cor.syl,p.val = "kr")



################################summary_table##########

sum_tab<- rbind(as.data.frame(em_bandf2), as.data.frame(em_bandm2), as.data.frame(em_durf), as.data.frame(em_durm), as.data.frame(em_mff2),as.data.frame(em_mfm2), as.data.frame(em_sfmf2), as.data.frame(em_sfmm2))
sum_tab1<- rbind(as.data.frame(em_band2.intro), as.data.frame(em_band.trill), as.data.frame(em_band2.syl),
                 as.data.frame(em_dur.intro),as.data.frame(em_dur.trill),as.data.frame(em_dur.syl),
                 as.data.frame(em_mf2.intro), as.data.frame(em_mf2.trill), as.data.frame(em_mf2.syl),
                 as.data.frame(em_sfm2.intro),as.data.frame(em_sfm.trill), as.data.frame(em_sfm.syl))
sum_tab2<- rbind(sum_tab, sum_tab1)
write.csv(sum_tab, file = "sex_sum.csv")
write.csv(sum_tab1, file = "comp_sum.csv")



library(ggpubr)
sum_img <- ggarrange(plotband, plot.minf, plot.dur, plot.sfm,
                     plot.band.f, plot.minf.f, plot.dur.f, plot.sfmf,
                     plot.band.m, plot.minf.m, plot.dur.m, plot.sfmm,
                     plot.band.i, plot.minf.i, plot.dur.i, plot.sfm.i,
                     plot.band.t, plot.minf.t, plot.dur.t, plot.sfm.t,
                     plot.band.s, plot.minf.s, plot.dur.s, plot.sfm.s,
                     labels = "",          
                     ncol = 4, nrow = 6)
print(sum_img)
ggsave(
  "sum_img.tiff",
  plot = last_plot(),
  units = "px",
  dpi = 800,
)
dev.off()

sum_img2 <- ggarrange(plotband, plot.band.f, plot.band.m, plot.band.i, plot.band.t, plot.band.s,
                      plot.minf, plot.minf.f, plot.minf.m, plot.minf.i, plot.minf.t, plot.minf.s,
                      plot.dur, plot.dur.f, plot.dur.m, plot.dur.i, plot.dur.t, plot.dur.s,
                      plot.sfm, plot.sfmf, plot.sfmm, plot.sfm.i, plot.sfm.t, plot.sfm.s,
                      labels = "",          
                      ncol = 6, nrow = 4)
print(sum_img2)
ggsave(
  "sum_img2.tiff",
  plot = last_plot(),
  units = "px",
  dpi = 800,
)
dev.off()



##############################
##########Broad scale metric evaluation########
############################################
snr_duet <- sig2noise(duet.param.1, mar = 0.1) ##SNR for DTW and SPCC

# subset ext. sel. tab.
est <- snr_duet[ave(x = snr_duet$SNR, 
                    paste0(snr_duet$State, snr_duet$Pair.no.), 
                    FUN = function(x) rank(x, ties.method = "first")) == 1, ]
est <- est[!is.na(est$Pair.no.), ]

###running SPCC####
cc_new <- xcorr(est, wl = 512, bp = c(0.5,4), ovlp = 70,
                wn = 'hanning', cor.method = "pearson", parallel = 2,
                path = NULL, pb = TRUE, na.rm = FALSE, output = "cor.mat",
                compare.matrix = NULL, type = "spectrogram", method = 1)
colnames(cc_new) <- est$Pair.no.
rownames(cc_new) <- est$Pair.no.
dew######plotting qgraph#####
library(qgraph)
xc_dist<- (1-cc_new)
colnames(xc_dist) <- est$Pair.no.
rownames(xc_dist) <- est$Pair.no.

jpeg('cc_network.jpeg', width=4000, height=2800, unit='px', res = 600)
qgraph(cc_new, graph = "cor",layout = "spring",palette = "colorblind", groups = est$State, labels = F,vsize=3, edge.label.cex = 1,legend.cex= 0.75)
dev.off()

###Running DTW on dominant frequency####
tail.cont <- read.csv("tail.csv") ##importing manually adjusted dominant frequency contour
tail.cont<-tail.cont[-1]
dfc_new_2 <- freq_DTW(X = est, type = "dominant", wl = 512, wl.freq = 512, col.alpha = 0.5, length.out = 100, 
                      wn = "hanning", ovlp = 70, bp = c(0.1, 3), threshold = 30, img = TRUE, parallel = 2, path = NULL, ts.df = tail.cont, 
                      img.suffix = "final_dfdt", pb = TRUE, clip.edges = F, window.type = "none", 
                      open.end = FALSE, scale = TRUE, frange.detec = FALSE,  fsmooth = 0.1, 
                      adjust.wl = TRUE, res = 200, propwidth = F)

qgraph::qgraph((dfc_new_2), palette = "colorblind", groups = est$State, layout = "spring", labels = T,vsize=3, edge.label.cex = 1,legend.cex= 0.75)

library(dplyr)
#########converting data into a string###########
sample<- inner_join(est, notemain1, by = "sound.files")
sample1 <- sample %>%  arrange(Pair.no.,selec.y, sound.files)
seqdf1 <- aggregate(sex ~ ., sample1[c(1,86)], paste0, collapse = "")

#####testizng distances between strings######
string.dist_new <- adist(seqdf1$sex, y = NULL, costs = NULL, counts = FALSE, partial = TRUE, ignore.case = TRUE, useBytes = FALSE)

####variation in terms of note composition########
colnames(string.dist_new) <- seqdf1$Pair.no.
rownames(string.dist_new) <- seqdf1$Pair.no.
hcnew <- hclust(as.dist(string.dist_new))
plot(hcnew, hang = -1, cex = 0.6)
rect.hclust(hcnew,k=3)
qgraph::qgraph(as.dist(string.dist_new), layout = "spring",palette = "colorblind", groups = est$State, labels = T,vsize=3, edge.label.cex = 1,legend.cex= 0.75)


######creating distance matrix based on locations###
library(geodist)
geo.dist<- geodist(
  est[c(59,60)],
  paired = FALSE,
  sequential = FALSE,
  pad = FALSE,
  measure = "geodesic"
)
colnames(geo.dist) <- est$Pair.no.
rownames(geo.dist) <- est$Pair.no.

library(vegan)
###variation in terms of spectrograph##
mantel.geodist<- mantel((xc_dist), geo.dist, permutations = 10000)

####variation in terms of freq. contour########
mantel.df1.geodist <- mantel((dfc_new_2), geo.dist, permutations = 10000)

####variation in terms of string########
mantel.ss.geodist<- mantel(as.dist(string.dist_new), geo.dist, permutations = 10000)


###########################
#######spectrogram similarity between neighbours#######
##############
dist.df <- as.data.frame(as.table(geo.dist))
cc.df<- as.data.frame(as.table(cc_new))

##################pairs very close together
neighbor <- subset(dist.df,dist.df$Freq < 2000)
neighbor <- subset(neighbor,neighbor$Freq > 0)
neighbor <- distinct(neighbor, Freq, .keep_all = TRUE)
neighbor.simil <- merge(cc.df, neighbor, by = c("Var1", "Var2"))
colnames(neighbor.simil) <- c("Pair1", "Pair2", "Correlation", "Distance")


# lm object#
neighbor.lm <- lm(Correlation ~ Distance, data = neighbor.simil)
summary(neighbor.lm)

# Create a ggplot with the lm object
g <- ggplot(neighbor.simil, aes(x = Distance, y = Correlation)) +
  geom_point(size = 5, color = "skyblue") +  # Adjust size and color as needed
  geom_smooth(method = "lm", se = T, color = "darkblue") +  # Add regression line
  theme_minimal() +  # Minimal theme
  theme(axis.text = element_text(size = 12),  # Adjust text size
        axis.title = element_text(size = 14),  # adjust axis titles
        plot.title = element_blank(),  # Remove plot title
        plot.subtitle = element_blank(),  # Remove plot subtitle
        plot.caption = element_blank()) +  # Remove plot caption
  labs(x = "Distance", y = "Spectrographic Correlation") +  # Axis labels
  scale_color_brewer(palette = "Set1")  # Colorblind friendly color palette
g
# Adjust color and other parameters as needed

ggsave(
  "neighbourLM.jpeg",
  g,
  width = 4800,
  height = 2000,
  units = "px",
  dpi = 700,
)
dev.off()





















