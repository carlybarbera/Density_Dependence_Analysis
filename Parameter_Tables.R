library(loo)
library(dplyr)
library(stringr)
library(rstan)


#### Reading csvs ####
m1 <-  read.csv("M1_Final.csv")
m2 <-  read.csv("M2_Final.csv")
m3 <-  read.csv("M3_Final.csv")
m4 <-  read.csv("M4_Final.csv")
m5 <-  read.csv("M5_Final.csv")
m6 <-  read.csv("M6_Final.csv")
m7 <-  read.csv("M7_Final.csv")
m8 <-  read.csv("M8_Final.csv")
m9 <-  read.csv("M9_Final.csv")
m10 <-  read.csv("M10_Final.csv")
m11 <-  read.csv("M11_Final.csv")
m12 <-  read.csv("M12_Final.csv")
m5.2 <-  read.csv("M5_Final_T2_NewPriors.csv")
m5.3 <-  read.csv("M5_Final_T3_NewPriors.csv")
#### end ####


#### reading RDS ####
M1 <-  readRDS("M1_Final.rds")
M2 <-  readRDS("M2_Final.rds")
M3 <-  readRDS("M3_Final.rds")
M4 <-  readRDS("M4_Final.rds")
M5 <-  readRDS("M5_Final.rds")
M6 <-  readRDS("M6_Final.rds")
M7 <-  readRDS("M7_Final.rds")
M8 <-  readRDS("M8_Final.rds")
M9 <-  readRDS("M9_Final.rds")
M10 <-  readRDS("M10_Final.rds")
M11 <-  readRDS("M11_Final.rds")
M12 <-  readRDS("M12_Final.rds")
M5.2 <-  readRDS("M5_Final_T2_NewPriors.rds")
M5.3 <-  readRDS("M5_Final_T3_NewPriors.rds")
#### end ####


#### extracting posteriors ####
posterior1 <- extract(M1)
posterior2 <- extract(M2)
posterior3 <- extract(M3)
posterior4 <- extract(M4)
posterior5 <- extract(M5)
posterior6 <- extract(M6)
posterior7 <- extract(M7)
posterior8 <- extract(M8)
posterior9 <- extract(M9)
posterior10 <- extract(M10)
posterior11 <- extract(M11)
posterior12 <- extract(M12)
posterior5.2 <- extract(M5.2)
posterior5.3 <- extract(M5.3)
#### end ####

# bde
# first to make a list of posteriors
# from all of the models
# for easier access
{bdelist <- list()
bdelist[[1]] <- posterior1$b_1_e
bdelist[[2]] <- posterior2$b_1_e
bdelist[[3]] <- posterior3$b_1_e
bdelist[[4]] <- posterior4$b_1_e
bdelist[[5]] <- posterior5$b_1_e
bdelist[[6]] <- posterior6$b_1_e
bdelist[[7]] <- posterior7$b_1_e
bdelist[[8]] <- posterior8$b_1_e
bdelist[[9]] <- posterior9$b_1_e
bdelist[[10]] <- posterior10$b_1_e
bdelist[[11]] <- posterior11$b_1_e
bdelist[[12]] <- posterior12$b_1_e
bdelist[[13]] <- posterior5.2$b_1_e
bdelist[[14]] <- posterior5.3$b_1_e
}
# and now conbining them into a table
{bde <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(bde) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  bde$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(bdelist)){
    bde$Median[i] <- median(bdelist[[i]])
  }
  
  bde$Median <- round(bde$Median, 3)
  
  for (i in 1:length(bdelist)){
    bde$Lower[i] <- round(quantile(bdelist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(bdelist)){
    bde$Upper[i] <- round(quantile(bdelist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(bde)){
    bde$`95% CrI`[i] <- paste("(",paste(bde$Lower[i],  bde$Upper[i], sep=","),")")
  }
  
  bde <- bde %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  bde$`95% CrI` <-  sub(",", ", ", bde$`95% CrI`)
  
  bde <- bde[,c(1,2,5)]}



# bhe
# making list
{bhelist <- list()
  bhelist[[1]] <- posterior1$b_2_e
  bhelist[[2]] <- posterior2$b_2_e
  bhelist[[3]] <- posterior3$b_2_e
  bhelist[[4]] <- posterior4$b_2_e
  bhelist[[5]] <- posterior5$b_2_e
  bhelist[[6]] <- posterior6$b_2_e
  bhelist[[7]] <- posterior7$b_2_e
  bhelist[[8]] <- posterior8$b_2_e
  bhelist[[9]] <- posterior9$b_2_e
  bhelist[[10]] <- posterior10$b_2_e
  bhelist[[11]] <- posterior11$b_2_e
  bhelist[[12]] <- posterior12$b_2_e
  bhelist[[13]] <- posterior5.2$b_2_e
  bhelist[[14]] <- posterior5.3$b_2_e}
# making table
{bhe <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(bhe) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  bhe$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2", "5.3")
  
  for (i in 1:length(bhelist)){
    bhe$Median[i] <- median(bhelist[[i]])
  }
  
  bhe$Median <- round(bhe$Median, 3)
  
  for (i in 1:length(bhelist)){
    bhe$Lower[i] <- round(quantile(bhelist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(bhelist)){
    bhe$Upper[i] <- round(quantile(bhelist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(bhe)){
    bhe$`95% CrI`[i] <- paste("(",paste(bhe$Lower[i],  bhe$Upper[i], sep=","),")")
  }
  
  bhe <- bhe %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  bhe$`95% CrI` <-  sub(",", ", ", bhe$`95% CrI`)
  
  bhe <- bhe[,c(1,2,5)]}


# bxe
# making the list
{bxelist <- list()
  bxelist[[1]] <- NA
  bxelist[[2]] <- NA
  bxelist[[3]] <- NA
  bxelist[[4]] <- posterior4$b_3_e
  bxelist[[5]] <- posterior5$b_3_e
  bxelist[[6]] <- posterior6$b_3_e
  bxelist[[7]] <- NA
  bxelist[[8]] <-  NA
  bxelist[[9]] <- NA
  bxelist[[10]] <- posterior10$b_3_e
  bxelist[[11]] <- posterior11$b_3_e
  bxelist[[12]] <- posterior12$b_3_e
  bxelist[[13]] <- posterior5.2$b_3_e
  bxelist[[14]] <- posterior5.3$b_3_e}
# making the table
{bxe <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(bxe) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  bxe$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(bxelist)){
    bxe$Median[i] <- ifelse(is.null(bxelist[[i]]), NA, median(bxelist[[i]]))
  }
  
  bxe$Median <- round(bxe$Median, 3)
  
  
  for (i in 1:length(bxelist)){
    bxe$Lower[i] <- ifelse(is.null(bxelist[[i]]), NA,
                           round(quantile(bxelist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(bxelist)){
    bxe$Upper[i] <- ifelse(is.null(bxelist[[i]]), NA,
                           round(quantile(bxelist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(bxe)){
    bxe$`95% CrI`[i] <- ifelse(is.na(bxe[i,3]), NA,
                               paste("(",paste(bxe$Lower[i],  bxe$Upper[i], sep=","),")"))
  }
  
  bxe <- bxe %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  bxe$`95% CrI` <-  sub(",", ", ", bxe$`95% CrI`)
  
  bxe <- bxe[,c(1,2,5)]}


# sigma
# making list
{sigmalist <- list()
  sigmalist[[1]] <- posterior1$sigma_b_0_l
  sigmalist[[2]] <- posterior2$sigma_b_0_l
  sigmalist[[3]] <- posterior3$sigma_b_0_l
  sigmalist[[4]] <- posterior4$sigma_b_0_l
  sigmalist[[5]] <- posterior5$sigma_b_0_l
  sigmalist[[6]] <- posterior6$sigma_b_0_l
  sigmalist[[7]] <- posterior7$sigma_b_0_l
  sigmalist[[8]] <- posterior8$sigma_b_0_l
  sigmalist[[9]] <- posterior9$sigma_b_0_l
  sigmalist[[10]] <- posterior10$sigma_b_0_l
  sigmalist[[11]] <- posterior11$sigma_b_0_l
  sigmalist[[12]] <- posterior12$sigma_b_0_l
  sigmalist[[13]] <- posterior5.2$sigma_b_0_l
  sigmalist[[14]] <- posterior5.3$sigma_b_0_l}
# making table
{sigma <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(sigma) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  sigma$Model <- c("1", "2", "3",
                   "4", "5", "6",
                   "7", "8", "9",
                   "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(sigmalist)){
    sigma$Median[i] <- median(sigmalist[[i]])
  }
  sigma$Median <- round(sigma$Median, 3)
  
  for (i in 1:length(sigmalist)){
    sigma$Lower[i] <- round(quantile(sigmalist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(sigmalist)){
    sigma$Upper[i] <- round(quantile(sigmalist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(sigma)){
    sigma$`95% CrI`[i] <- paste("(",paste(sigma$Lower[i],  sigma$Upper[i], sep=","),")")
  }
  
  sigma <- sigma %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  sigma$`95% CrI` <-  sub(",", ", ", sigma$`95% CrI`)
  
  sigma <- sigma[,c(1,2,5)]}


# tm1
# making list
{tm1list <- list()
  tm1list[[1]] <- posterior1$t_m1
  tm1list[[2]] <- posterior2$t_m1
  tm1list[[3]] <- posterior3$t_m1
  tm1list[[4]] <- posterior4$t_m1
  tm1list[[5]] <- posterior5$t_m1
  tm1list[[6]] <- posterior6$t_m1
  tm1list[[7]] <- posterior7$t_m1
  tm1list[[8]] <- posterior8$t_m1
  tm1list[[9]] <- posterior9$t_m1
  tm1list[[10]] <- posterior10$t_m1
  tm1list[[11]] <- posterior11$t_m1
  tm1list[[12]] <- posterior12$t_m1
  tm1list[[13]] <- posterior5.2$t_m1
  tm1list[[14]] <- posterior5.3$t_m1}
# making table
{tm1 <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(tm1) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  tm1$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(tm1list)){
    tm1$Median[i] <- median(tm1list[[i]])
  }
  
  tm1$Median <- round(tm1$Median, 3)
  
  for (i in 1:length(tm1list)){
    tm1$Lower[i] <- round(quantile(tm1list[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(tm1list)){
    tm1$Upper[i] <- round(quantile(tm1list[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(tm1)){
    tm1$`95% CrI`[i] <- paste("(",paste(tm1$Lower[i],  tm1$Upper[i], sep=","),")")
  }
  
  tm1 <- tm1 %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  tm1$`95% CrI` <-  sub(",", ", ", tm1$`95% CrI`)
  
  tm1 <- tm1[,c(1,2,5)]}


# tm2
# making list
{tm2list <- list()
  tm2list[[1]] <- posterior1$t_m2
  tm2list[[2]] <- posterior2$t_m2
  tm2list[[3]] <- posterior3$t_m2
  tm2list[[4]] <- posterior4$t_m2
  tm2list[[5]] <- posterior5$t_m2
  tm2list[[6]] <- posterior6$t_m2
  tm2list[[7]] <- posterior7$t_m2
  tm2list[[8]] <- posterior8$t_m2
  tm2list[[9]] <- posterior9$t_m2
  tm2list[[10]] <- posterior10$t_m2
  tm2list[[11]] <- posterior11$t_m2
  tm2list[[12]] <- posterior12$t_m2
  tm2list[[13]] <- posterior5.2$t_m2
  tm2list[[14]] <- posterior5.3$t_m2}
# making table
{tm2 <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(tm2) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  tm2$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(tm2list)){
    tm2$Median[i] <- median(tm2list[[i]])
  }
  
  tm2$Median <- round(tm2$Median, 3)
  
  for (i in 1:length(tm2list)){
    tm2$Lower[i] <- round(quantile(tm2list[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(tm2list)){
    tm2$Upper[i] <- round(quantile(tm2list[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(tm2)){
    tm2$`95% CrI`[i] <- paste("(",paste(tm2$Lower[i],  tm2$Upper[i], sep=","),")")
  }
  
  tm2 <- tm2 %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  tm2$`95% CrI` <-  sub(",", ", ", tm2$`95% CrI`)
  
  tm2 <- tm2[,c(1,2,5)]}


# b1m
# making list
{b1mlist <- list()
  b1mlist[[1]] <- posterior1$b_1_m
  b1mlist[[2]] <- posterior2$b_1_m
  b1mlist[[3]] <- posterior3$b_1_m
  b1mlist[[4]] <- posterior4$b_1_m
  b1mlist[[5]] <- posterior5$b_1_m
  b1mlist[[6]] <- posterior6$b_1_m
  b1mlist[[7]] <- posterior7$b_1_m
  b1mlist[[8]] <- posterior8$b_1_m
  b1mlist[[9]] <- posterior9$b_1_m
  b1mlist[[10]] <- posterior10$b_1_m
  b1mlist[[11]] <- posterior11$b_1_m
  b1mlist[[12]] <- posterior12$b_1_m
  b1mlist[[13]] <- posterior5.2$b_1_m
  b1mlist[[14]] <- posterior5.3$b_1_m}
# making table
{b1m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b1m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b1m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(b1mlist)){
    b1m$Median[i] <- median(b1mlist[[i]])
  }
  b1m$Median <- round(b1m$Median, 3)
  
  for (i in 1:length(b1mlist)){
    b1m$Lower[i] <- round(quantile(b1mlist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(b1mlist)){
    b1m$Upper[i] <- round(quantile(b1mlist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(b1m)){
    b1m$`95% CrI`[i] <- paste("(",paste(b1m$Lower[i],  b1m$Upper[i], sep=","),")")
  }
  
  b1m <- b1m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b1m$`95% CrI` <-  sub(",", ", ", b1m$`95% CrI`)
  
  b1m <- b1m[,c(1,2,5)]}


# b2m
# making list
{b2mlist <- list()
  b2mlist[[1]] <- posterior1$b_2_m
  b2mlist[[2]] <- posterior2$b_2_m
  b2mlist[[3]] <- posterior3$b_2_m
  b2mlist[[4]] <- posterior4$b_2_m
  b2mlist[[5]] <- posterior5$b_2_m
  b2mlist[[6]] <- posterior6$b_2_m
  b2mlist[[7]] <- posterior7$b_2_m
  b2mlist[[8]] <- posterior8$b_2_m
  b2mlist[[9]] <- posterior9$b_2_m
  b2mlist[[10]] <- posterior10$b_2_m
  b2mlist[[11]] <- posterior11$b_2_m
  b2mlist[[12]] <- posterior12$b_2_m
  b2mlist[[13]] <- posterior5.2$b_2_m
  b2mlist[[14]] <- posterior5.3$b_2_m}
# making table
{b2m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b2m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b2m$Model <-c("1", "2", "3",
                "4", "5", "6",
                "7", "8", "9",
                "10", "11", "12","5.2", "5.3")
  
  for (i in 1:length(b2mlist)){
    b2m$Median[i] <- median(b2mlist[[i]])
  }
  b2m$Median <- round(b2m$Median, 3)
  
  for (i in 1:length(b2mlist)){
    b2m$Lower[i] <- round(quantile(b2mlist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(b2mlist)){
    b2m$Upper[i] <- round(quantile(b2mlist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(b2m)){
    b2m$`95% CrI`[i] <- paste("(",paste(b2m$Lower[i],  b2m$Upper[i], sep=","),")")
  }
  
  b2m <- b2m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b2m$`95% CrI` <-  sub(",", ", ", b2m$`95% CrI`)
  
  b2m <- b2m[,c(1,2,5)]}


# b3m
# making list
{b3mlist <- list()
  b3mlist[[1]] <- posterior1$b_3_m
  b3mlist[[2]] <- posterior2$b_3_m
  b3mlist[[3]] <- posterior3$b_3_m
  b3mlist[[4]] <- posterior4$b_3_m
  b3mlist[[5]] <- posterior5$b_3_m
  b3mlist[[6]] <- posterior6$b_3_m
  b3mlist[[7]] <- posterior7$b_3_m
  b3mlist[[8]] <- posterior8$b_3_m
  b3mlist[[9]] <- posterior9$b_3_m
  b3mlist[[10]] <- posterior10$b_3_m
  b3mlist[[11]] <- posterior11$b_3_m
  b3mlist[[12]] <- posterior12$b_3_m
  b3mlist[[13]] <- posterior5.2$b_3_m
  b3mlist[[14]] <- posterior5.3$b_3_m}
# making table
{b3m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b3m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b3m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(b3mlist)){
    b3m$Median[i] <- median(b3mlist[[i]])
  }
  b3m$Median <- round(b3m$Median, 3)
  for (i in 1:length(b3mlist)){
    b3m$Lower[i] <- round(quantile(b3mlist[[i]], c( 0.025 , 0.975 ))[1],2)
  }
  for (i in 1:length(b3mlist)){
    b3m$Upper[i] <- round(quantile(b3mlist[[i]], c( 0.025 , 0.975 ))[2],2)
  }
  for (i in 1:nrow(b3m)){
    b3m$`95% CrI`[i] <- paste("(",paste(b3m$Lower[i],  b3m$Upper[i], sep=","),")")
  }
  
  b3m <- b3m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b3m$`95% CrI` <-  sub(",", ", ", b3m$`95% CrI`)
  
  b3m <- b3m[,c(1,2,5)]}


# b4m
# making list
{b4mlist <- list()
  b4mlist[[1]] <- posterior1$b_4_m
  b4mlist[[2]] <- posterior2$b_4_m
  b4mlist[[3]] <- posterior3$b_4_m
  b4mlist[[4]] <- posterior4$b_4_m
  b4mlist[[5]] <- posterior5$b_4_m
  b4mlist[[6]] <- posterior6$b_4_m
  b4mlist[[7]] <- posterior7$b_4_m
  b4mlist[[8]] <- posterior8$b_4_m
  b4mlist[[9]] <- posterior9$b_4_m
  b4mlist[[10]] <- posterior10$b_4_m
  b4mlist[[11]] <- posterior11$b_4_m
  b4mlist[[12]] <- posterior12$b_4_m
  b4mlist[[13]] <- posterior5.2$b_4_m
  b4mlist[[14]] <- posterior5.3$b_4_m}
# making table
{b4m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b4m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b4m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(b4mlist)){
    b4m$Median[i] <- ifelse(is.null(b4mlist[[i]]), NA, median(b4mlist[[i]]))
  }
  
  b4m$Median <- round(b4m$Median, 3)
  
  for (i in 1:length(b4mlist)){
    b4m$Lower[i] <- ifelse(is.null(b4mlist[[i]]), NA,
                           round(quantile(b4mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b4mlist)){
    b4m$Upper[i] <- ifelse(is.null(b4mlist[[i]]), NA,
                           round(quantile(b4mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b4m)){
    b4m$`95% CrI`[i] <- ifelse(is.na(b4m[i,3]), NA,
                               paste("(",paste(b4m$Lower[i],  b4m$Upper[i], sep=","),")"))
  }
  
  b4m <- b4m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b4m$`95% CrI` <-  sub(",", ", ", b4m$`95% CrI`)
  
  b4m <- b4m[,c(1,2,5)]}


# b5m
# making list
{b5mlist <- list()
  b5mlist[[1]] <- posterior1$b_5_m
  b5mlist[[2]] <- posterior2$b_5_m
  b5mlist[[3]] <- posterior3$b_5_m
  b5mlist[[4]] <- posterior4$b_5_m
  b5mlist[[5]] <- posterior5$b_5_m
  b5mlist[[6]] <- posterior6$b_5_m
  b5mlist[[7]] <- posterior7$b_5_m
  b5mlist[[8]] <- posterior8$b_5_m
  b5mlist[[9]] <- posterior9$b_5_m
  b5mlist[[10]] <- posterior10$b_5_m
  b5mlist[[11]] <- posterior11$b_5_m
  b5mlist[[12]] <- posterior12$b_5_m
  b5mlist[[13]] <- posterior5.2$b_5_m
  b5mlist[[14]] <- posterior5.3$b_5_m}
# making table
{b5m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b5m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b5m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(b5mlist)){
    b5m$Median[i] <- ifelse(is.null(b5mlist[[i]]), NA, median(b5mlist[[i]]))
  }
  
  b5m$Median <- round(b5m$Median, 3)
  
  for (i in 1:length(b5mlist)){
    b5m$Lower[i] <- ifelse(is.null(b5mlist[[i]]), NA,
                           round(quantile(b5mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b5mlist)){
    b5m$Upper[i] <- ifelse(is.null(b5mlist[[i]]), NA,
                           round(quantile(b5mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b5m)){
    b5m$`95% CrI`[i] <- ifelse(is.na(b5m[i,3]), NA,
                               paste("(",paste(b5m$Lower[i],  b5m$Upper[i], sep=","),")"))
  }
  
  b5m <- b5m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b5m$`95% CrI` <-  sub(",", ", ", b5m$`95% CrI`)
  
  b5m <- b5m[,c(1,2,5)]}



# b6m
# making list
{b6mlist <- list()
  b6mlist[[1]] <- posterior1$b_6_m
  b6mlist[[2]] <- posterior2$b_6_m
  b6mlist[[3]] <- posterior3$b_6_m
  b6mlist[[4]] <- posterior4$b_6_m
  b6mlist[[5]] <- posterior5$b_6_m
  b6mlist[[6]] <- posterior6$b_6_m
  b6mlist[[7]] <- posterior7$b_6_m
  b6mlist[[8]] <- posterior8$b_6_m
  b6mlist[[9]] <- posterior9$b_6_m
  b6mlist[[10]] <- posterior10$b_6_m
  b6mlist[[11]] <- posterior11$b_6_m
  b6mlist[[12]] <- posterior12$b_6_m
  b6mlist[[13]] <- posterior5.2$b_6_m
  b6mlist[[14]] <- posterior5.3$b_6_m}
# making table
{b6m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b6m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b6m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(b6mlist)){
    b6m$Median[i] <- ifelse(is.null(b6mlist[[i]]), NA, median(b6mlist[[i]]))
  }
  
  b6m$Median <- round(b6m$Median, 3)
  
  for (i in 1:length(b6mlist)){
    b6m$Lower[i] <- ifelse(is.null(b6mlist[[i]]), NA,
                           round(quantile(b6mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b6mlist)){
    b6m$Upper[i] <- ifelse(is.null(b6mlist[[i]]), NA,
                           round(quantile(b6mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b6m)){
    b6m$`95% CrI`[i] <- ifelse(is.na(b6m[i,3]), NA,
                               paste("(",paste(b6m$Lower[i],  b6m$Upper[i], sep=","),")"))
  }
  
  b6m <- b6m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b6m$`95% CrI` <-  sub(",", ", ", b6m$`95% CrI`)
  
  b6m <- b6m[,c(1,2,5)]}


# b7m
# making list
{b7mlist <- list()
  b7mlist[[1]] <- posterior1$b_7_m
  b7mlist[[2]] <- posterior2$b_7_m
  b7mlist[[3]] <- posterior3$b_7_m
  b7mlist[[4]] <- posterior4$b_7_m
  b7mlist[[5]] <- posterior5$b_7_m
  b7mlist[[6]] <- posterior6$b_7_m
  b7mlist[[7]] <- posterior7$b_7_m
  b7mlist[[8]] <- posterior8$b_7_m
  b7mlist[[9]] <- posterior9$b_7_m
  b7mlist[[10]] <- posterior10$b_7_m
  b7mlist[[11]] <- posterior11$b_7_m
  b7mlist[[12]] <- posterior12$b_7_m
  b7mlist[[13]] <- posterior5.2$b_7_m
  b7mlist[[14]] <- posterior5.3$b_7_m}
# making table
{b7m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b7m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b7m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(b7mlist)){
    b7m$Median[i] <- ifelse(is.null(b7mlist[[i]]), NA, median(b7mlist[[i]]))
  }
  
  b7m$Median <- round(b7m$Median, 3)
  
  for (i in 1:length(b7mlist)){
    b7m$Lower[i] <- ifelse(is.null(b7mlist[[i]]), NA,
                           round(quantile(b7mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b7mlist)){
    b7m$Upper[i] <- ifelse(is.null(b7mlist[[i]]), NA,
                           round(quantile(b7mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b7m)){
    b7m$`95% CrI`[i] <- ifelse(is.na(b7m[i,3]), NA,
                               paste("(",paste(b7m$Lower[i],  b7m$Upper[i], sep=","),")"))
  }
  
  b7m <- b7m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b7m$`95% CrI` <-  sub(",", ", ", b7m$`95% CrI`)
  
  b7m <- b7m[,c(1,2,5)]}


# mm
# making list
{mmlist <- list()
  mmlist[[1]] <- posterior1$m_m
  mmlist[[2]] <- posterior2$m_m
  mmlist[[3]] <- posterior3$m_m
  mmlist[[4]] <- posterior4$m_m
  mmlist[[5]] <- posterior5$m_m
  mmlist[[6]] <- posterior6$m_m
  mmlist[[7]] <- posterior7$m_m
  mmlist[[8]] <- posterior8$m_m
  mmlist[[9]] <- posterior9$m_m
  mmlist[[10]] <- posterior10$m_m
  mmlist[[11]] <- posterior11$m_m
  mmlist[[12]] <- posterior12$m_m
  mmlist[[13]] <- posterior5.2$m_m
  mmlist[[14]] <- posterior5.3$m_m}
# making table
{mm <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(mm) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  mm$Model <- c("1", "2", "3",
                "4", "5", "6",
                "7", "8", "9",
                "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(mmlist)){
    mm$Median[i] <- ifelse(is.null(mmlist[[i]]), NA, median(mmlist[[i]]))
  }
  
  mm$Median <- round(mm$Median, 3)
  
  for (i in 1:length(mmlist)){
    mm$Lower[i] <- ifelse(is.null(mmlist[[i]]), NA,
                          round(quantile(mmlist[[i]], c( 0.025 , 0.975 ),
                                         na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(mmlist)){
    mm$Upper[i] <- ifelse(is.null(mmlist[[i]]), NA,
                          round(quantile(mmlist[[i]], c( 0.025 , 0.975 ),
                                         na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(mm)){
    mm$`95% CrI`[i] <- ifelse(is.na(mm[i,3]), NA,
                              paste("(",paste(mm$Lower[i],  mm$Upper[i], sep=","),")"))
  }
  
  mm <- mm %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  mm$`95% CrI` <-  sub(",", ", ", mm$`95% CrI`)
  
  mm <- mm[,c(1,2,5)]}





# b0m
# b0making list
{b0mlist <- list()
  b0mlist[[1]] <- posterior1$b_0_m
  b0mlist[[2]] <- posterior2$b_0_m
  b0mlist[[3]] <- posterior3$b_0_m
  b0mlist[[4]] <- posterior4$b_0_m
  b0mlist[[5]] <- posterior5$b_0_m
  b0mlist[[6]] <- posterior6$b_0_m
  b0mlist[[7]] <- posterior7$b_0_m
  b0mlist[[8]] <- posterior8$b_0_m
  b0mlist[[9]] <- posterior9$b_0_m
  b0mlist[[10]] <- posterior10$b_0_m
  b0mlist[[11]] <- posterior11$b_0_m
  b0mlist[[12]] <- posterior12$b_0_m
  b0mlist[[13]] <- posterior5.2$b_0_m
  b0mlist[[14]] <- posterior5.3$b_0_m}
# b0making table
{b0m <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b0m) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b0m$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12", "5.2","5.3")
  
  for (i in 1:length(b0mlist)){
    b0m$Median[i] <- ifelse(is.null(b0mlist[[i]]), NA, median(b0mlist[[i]]))
  }
  
  b0m$Median <- round(b0m$Median, 3)
  
  for (i in 1:length(b0mlist)){
    b0m$Lower[i] <- ifelse(is.null(b0mlist[[i]]), NA,
                           round(quantile(b0mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b0mlist)){
    b0m$Upper[i] <- ifelse(is.null(b0mlist[[i]]), NA,
                           round(quantile(b0mlist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b0m)){
    b0m$`95% CrI`[i] <- ifelse(is.na(b0m[i,3]), NA,
                               paste("(",paste(b0m$Lower[i],  b0m$Upper[i], sep=","),")"))
  }
  
  b0m <- b0m %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b0m$`95% CrI` <-  sub(",", ", ", b0m$`95% CrI`)
  
  b0m <- b0m[,c(1,2,5)]}

# b0l
# b0laking list
{b0llist <- list()
  b0llist[[1]] <- posterior1$b_0_l
  b0llist[[2]] <- posterior2$b_0_l
  b0llist[[3]] <- posterior3$b_0_l
  b0llist[[4]] <- posterior4$b_0_l
  b0llist[[5]] <- posterior5$b_0_l
  b0llist[[6]] <- posterior6$b_0_l
  b0llist[[7]] <- posterior7$b_0_l
  b0llist[[8]] <- posterior8$b_0_l
  b0llist[[9]] <- posterior9$b_0_l
  b0llist[[10]] <- posterior10$b_0_l
  b0llist[[11]] <- posterior11$b_0_l
  b0llist[[12]] <- posterior12$b_0_l
  b0llist[[13]] <- posterior5.2$b_0_l
  b0llist[[14]] <- posterior5.3$b_0_l}
# b0laking table
{b0l <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(b0l) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  b0l$Model <- c("1", "2", "3",
                 "4", "5", "6",
                 "7", "8", "9",
                 "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(b0llist)){
    b0l$Median[i] <- ifelse(is.null(b0llist[[i]]), NA, median(b0llist[[i]]))
  }
  
  b0l$Median <- round(b0l$Median, 3)
  
  for (i in 1:length(b0llist)){
    b0l$Lower[i] <- ifelse(is.null(b0llist[[i]]), NA,
                           round(quantile(b0llist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(b0llist)){
    b0l$Upper[i] <- ifelse(is.null(b0llist[[i]]), NA,
                           round(quantile(b0llist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(b0l)){
    b0l$`95% CrI`[i] <- ifelse(is.na(b0l[i,3]), NA,
                               paste("(",paste(b0l$Lower[i],  b0l$Upper[i], sep=","),")"))
  }
  
  b0l <- b0l %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  b0l$`95% CrI` <-  sub(",", ", ", b0l$`95% CrI`)
  
  b0l <- b0l[,c(1,2,5)]}



# phi
# phiaking list
{philist <- list()
  philist[[1]] <- posterior1$phi
  philist[[2]] <- posterior2$phi
  philist[[3]] <- posterior3$phi
  philist[[4]] <- posterior4$phi
  philist[[5]] <- posterior5$phi
  philist[[6]] <- posterior6$phi
  philist[[7]] <- posterior7$phi
  philist[[8]] <- posterior8$phi
  philist[[9]] <- posterior9$phi
  philist[[10]] <- posterior10$phi
  philist[[11]] <- posterior11$phi
  philist[[12]] <- posterior12$phi
  philist[[13]] <- posterior5.2$phi
  philist[[14]] <- posterior5.3$phi}
# phi
# making table
{phi <- as.data.frame(matrix(NA, nrow = 14, ncol = 5))
  colnames(phi) <- c("Model", "Median", "Lower", "Upper", "95% CrI")
  phi$Model <-c("1", "2", "3",
                "4", "5", "6",
                "7", "8", "9",
                "10", "11", "12","5.2","5.3")
  
  for (i in 1:length(philist)){
    phi$Median[i] <- ifelse(is.null(philist[[i]]), NA, median(philist[[i]]))
  }
  
  phi$Median <- round(phi$Median, 3)
  
  for (i in 1:length(philist)){
    phi$Lower[i] <- ifelse(is.null(philist[[i]]), NA,
                           round(quantile(philist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[1],2) )
  }
  
  for (i in 1:length(philist)){
    phi$Upper[i] <- ifelse(is.null(philist[[i]]), NA,
                           round(quantile(philist[[i]], c( 0.025 , 0.975 ),
                                          na.rm = TRUE)[2],2) )
  }
  
  
  for (i in 1:nrow(phi)){
    phi$`95% CrI`[i] <- ifelse(is.na(phi[i,3]), NA,
                               paste("(",paste(phi$Lower[i],  phi$Upper[i], sep=","),")"))
  }
  
  phi <- phi %>% 
    mutate(across(where(is.character), str_remove_all, pattern = fixed(" ")))
  
  phi$`95% CrI` <-  sub(",", ", ", phi$`95% CrI`)
  
  phi <- phi[,c(1,2,5)]}





library(writexl)

write_xlsx(bde,  "bde_Table.xls", format_headers = T)
write_xlsx(bhe,  "bhe_Table.xls", format_headers = T)
write_xlsx(bxe,"bxe_Table.xls", format_headers = T)
write_xlsx(sigma, "sigma_Table.xls", format_headers = T)
write_xlsx(tm1, "tm1_Table.xls", format_headers = T)
write_xlsx(tm2, "tm2_Table.xls", format_headers = T)
write_xlsx(b1m, "b1m_Table.xls", format_headers = T)
write_xlsx(b2m, "b2m_Table.xls", format_headers = T)
write_xlsx(b3m,  "b3m_Table.xls", format_headers = T)
write_xlsx(b4m, "b4m_Table.xls", format_headers = T)
write_xlsx(b5m, "b5m_Table.xls", format_headers = T)
write_xlsx(b6m, "b6m_Table.xls", format_headers = T)
write_xlsx(b7m,  "b7m_Table.xls", format_headers = T)
write_xlsx(mm,  "m_m_Table.xls", format_headers = T)
write_xlsx(b0m, "b0m_Table.xls", format_headers = T)
write_xlsx(b0l, "b0l_Table.xls", format_headers = T)
write_xlsx(phi, "phi_Table.xls", format_headers = T)


median(posterior5.2$b_3_m2)
median(posterior5.3$b_3_m2)
median(posterior5.3$k)

quantile(posterior5.2$b_3_m2, c( 0.025 , 0.975 ))
quantile(posterior5.3$b_3_m2, c( 0.025 , 0.975 ))
quantile(posterior5.3$k, c( 0.025 , 0.975 ))







