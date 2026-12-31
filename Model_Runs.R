
library(rstan)


dat20 <- read.csv("Data_For_Models.csv")



M1_T1 <- stan(file = 'Model_Stan_Code/M1_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M1_T1, file = "M1_Final.rds")
sum1.1 <- summary(M1_T1)
sum1.1 <- sum1.1$summary
write.csv(sum1.1, file = "M1_Final.csv")

M2_T1 <- stan(file = 'Model_Stan_Code/M2_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M2_T1, file = "M2_Final.rds")
sum2.1 <- summary(M2_T1)
sum2.1 <- sum2.1$summary
write.csv(sum2.1, file = "M2_Final.csv")


M3_T1 <- stan(file = 'Model_Stan_Code/M3_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          hb_2 = dat20$hb_2,
                          hb_3 = dat20$hb_3,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M3_T1, file = "M3_Final.rds")
sum3.1 <- summary(M3_T1)
sum3.1 <- sum3.1$summary
write.csv(sum3.1, file = "M3_Final.csv")

M4_T1 <- stan(file = 'Model_Stan_Code/M4_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M4_T1, file = "M4_Final.rds")
sum4.1 <- summary(M4_T1)
sum4.1 <- sum4.1$summary
write.csv(sum4.1, file = "M4_Final.csv")

M5_T1 <- stan(file = 'Model_Stan_Code/M5_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M5_T1, file = "M5_Final.rds")
sum5.1 <- summary(M5_T1)
sum5.1 <- sum5.1$summary
write.csv(sum5.1, file = "M5_Final.csv")


M6_T1 <- stan(file = 'Model_Stan_Code/M6_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          hb_2 = dat20$hb_2,
                          hb_3 = dat20$hb_3,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M6_T1, file = "M6_Final.rds")
sum6.1 <- summary(M6_T1)
sum6.1 <- sum6.1$summary
write.csv(sum6.1, file = "M6_Final.csv")

M7_T1 <- stan(file = 'Model_Stan_Code/M7_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M7_T1, file = "M7_Final.rds")
sum7.1 <- summary(M7_T1)
sum7.1 <- sum7.1$summary
write.csv(sum7.1, file = "M7_Final.csv")


M8_T1 <- stan(file = 'Model_Stan_Code/M8_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M8_T1, file = "M8_Final.rds")
sum8.1 <- summary(M8_T1)
sum8.1 <- sum8.1$summary
write.csv(sum8.1, file = "M8_Final.csv")


M9_T1 <- stan(file = 'Model_Stan_Code/M9_Final_Type1.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          hb_2 = dat20$hb_2,
                          hb_3 = dat20$hb_3,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M9_T1, file = "M9_Final.rds")
sum9.1 <- summary(M9_T1)
sum9.1 <- sum9.1$summary
write.csv(sum9.1, file = "M9_Final.csv")


M10_T1 <- stan(file = 'Model_Stan_Code/M10_Final_Type1.stan', 
               data = list(o = dat20$Total.Midge, 
                           RE = dat20$RETrap, 
                           s = dat20$s, h = dat20$h.scale,
                           hraw = dat20$Head,
                           d = dat20$d.scale, time = dat20$Time), 
               chains = 4,iter = 10000, cores = 4, 
               control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M10_T1, file = "M10_Final.rds")
sum10.1 <- summary(M10_T1)
sum10.1 <- sum10.1$summary
write.csv(sum10.1, file = "M10_Final.csv")

M11_T1 <- stan(file = 'Model_Stan_Code/M11_Final_Type1.stan', 
               data = list(o = dat20$Total.Midge, 
                           RE = dat20$RETrap, 
                           s = dat20$s, h = dat20$h.scale,
                           hraw = dat20$Head,
                           hb_1 = dat20$hb_1,
                           d = dat20$d.scale, time = dat20$Time), 
               chains = 4,iter = 10000, cores = 4, 
               control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M11_T1, file = "M11_Final.rds")
sum11.1 <- summary(M11_T1)
sum11.1 <- sum11.1$summary
write.csv(sum11.1, file = "M11_Final.csv")

M12_T1 <- stan(file = 'Model_Stan_Code/M12_Final_Type1.stan', 
               data = list(o = dat20$Total.Midge, 
                           RE = dat20$RETrap, 
                           s = dat20$s, h = dat20$h.scale,
                           hraw = dat20$Head,
                           hb_1 = dat20$hb_1,
                           hb_2 = dat20$hb_2,
                           hb_3 = dat20$hb_3,
                           d = dat20$d.scale, time = dat20$Time), 
               chains = 4,iter = 10000, cores = 4, 
               control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M12_T1, file = "M12_Final.rds")
sum12.1 <- summary(M12_T1)
sum12.1 <- sum12.1$summary
write.csv(sum12.1, file = "M12_Final.csv")



M5_T2 <- stan(file = 'Model_Stan_Code/M5_Final_Type2.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M5_T2, file = "M5_Final_T2.rds")
sum5.2 <- summary(M5_T2)
sum5.2 <- sum5.2$summary
write.csv(sum5.2, file = "M5_Final_T2.csv")



M5_T3 <- stan(file = 'Model_Stan_Code/M5_Final_Type3.stan', 
              data = list(o = dat20$Total.Midge, 
                          RE = dat20$RETrap, 
                          s = dat20$s, h = dat20$h.scale,
                          hraw = dat20$Head,
                          hb_1 = dat20$hb_1,
                          d = dat20$d.scale, time = dat20$Time), 
              chains = 4,iter = 10000, cores = 4, 
              control=list(adapt_delta = 0.99, max_treedepth = 15))
saveRDS(M5_T3, file = "M5_Final_T3.rds")
sum5.3 <- summary(M5_T3)
sum5.3 <- sum5.3$summary
write.csv(sum5.3, file = "M5_Final_T3.csv")






