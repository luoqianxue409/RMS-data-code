############ R packages ############
library(stringr)
library(openxlsx)
library("survival")
library("survminer")
require("survminer")

file_path <- 'C:\\Users\\Admin\\Desktop'
survival_file <- "cox PFSOS115.xlsx"
setwd(file_path)
mydat <- read.xlsx(survival_file,colNames = T, sheet = 1)


covariates <- colnames(mydat)[6:ncol(mydat)]

mult_formula_f <- sapply(covariates,function(x)as.formula(paste('Surv(OS, OS_status) ~ ', x)))
mult_model_f <- lapply(mult_formula_f, function(x){coxph(x, data=mydat)})
mult_result_f <- lapply(mult_model_f,
                        function(x){ 
                          x <- summary(x)
                          co <- signif(x$coefficients[, "coef"][1], digits = 5)
                          hr <- signif(x$coefficients[, "exp(coef)"][1], digits = 3)
                          p.waldz <- signif(x$coefficients[, "Pr(>|z|)"], digits = 3)
                          p.logrank <- signif(x$sctest["pvalue"], digits = 3)
                          HR.confint.lower <- signif(x$conf.int[,"lower .95"][1], digits =3)
                          HR.confint.upper <- signif(x$conf.int[,"upper .95"][1], digits =3)
                          HR <- paste0(hr,"(",HR.confint.lower, "~", HR.confint.upper, ")")
                          res<-c(co, HR, p.waldz, p.logrank)
                          names(res)<-c("Beta", "HR(95% CI for HR)", "Z_pval","Logrank_pval")
                          return(res)
                        })
results_f <- t(as.data.frame(mult_result_f, check.names = FALSE))
coxout_f <- as.data.frame(results_f)
write.table(coxout_f, file="C:\\Users\\Admin\\Desktop\\OSCOX.all.tsv", row.names = T, col.names = T, sep = '\t', quote = F)
mark <- coxout_f[which(as.numeric(as.character(coxout_f$Logrank_pval))<=0.1), ]
write.table(mark, file="C:\\Users\\Admin\\Desktop\\OSCOX.marked.tsv", row.names = T, col.names = T, sep = '\t', quote = F)

#####cox multi####
library(rms)
library(Hmisc)
file_path <- 'C:\\Users\\Admin\\Desktop'
survival_file <- "cox PFSOS115.xlsx"
setwd(file_path)
t <- read.xlsx(survival_file,colNames = T, sheet = 1)

fit2<-coxph(Surv(PFS,PFS_status)~Stage+Model+Differentiation+Histology,data=t)

summary(fit2)

x<-summary(fit2) 
result<- as.data.frame(coef(x)) 
HR <- round(x$coefficients[, "exp(coef)"], digits = 2) 
HR.CI.lower <- round(x$conf.int[,"lower .95"], digits =2) 
HR.CI.upper <- round(x$conf.int[,"upper .95"], digits =2) 
HR <- paste0(HR,"(",HR.CI.lower, "-", HR.CI.upper, ")") 
result$HR<-HR 
result$HR.CI.lower<-HR.CI.lower 
result$HR.CI.upper<-HR.CI.upper 
write.table(result, file="C:\\Users\\Admin\\Desktop\\PFS cox.csv", row.names = T, col.names = T, sep = ',', quote = F)



rm(list = ls())
########### forest plot ###########
# 1. file path
setwd("C:\\Users\\Admin\\Desktop")
# 2. file name
datafile = "forest allPFS.xlsx"
# 3. xticks,make sure all 0 are changed to a very small number for logrithmic x-axis
xticks = c(0.01, 0.1, 0.5,1,10)
library(openxlsx)

############ input file ############
tbl <- read.xlsx(datafile,colNames = T, sheet = 1)
############ forest plot ############
library(forestplot)
forestplot(tbl[,1:4], 
           mean = tbl$HR, lower = tbl$lower95, upper = tbl$upper95,
           title = "",
           xlab="Hazard Ratio",
           #new_page = TRUE,
           cex=2,
           xticks.digits = 0,
           #is.summary=c(FALSE,TRUE,rep(FALSE,8),TRUE),
           clip=c(0.1,100), 
           xticks = xticks,
           boxsize = 0.2,
           graph.pos = 3,
           lty.ci = 7,  
           lwd.ci = 2, 
           txt_gp = fpTxtGp(ticks = gpar(cex=1),xlab = gpar(cex = 1.2),cex=1),
           xlog= TRUE, 
           col=fpColors(box="black",line="black", summary="dodgerblue2"))
