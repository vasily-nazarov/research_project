b<-a%>%
  select(Sex,Num6,Num7,Num8,Inc4,Inc5,Inc5_1,Inc5_2,Inc5_3,Inc5_4,Inc5_5,Inc5_6,Inc5_7, Inc1_1, Inc1_2, Inc1_3, Inc1_4,Inc2_1,Inc2_2,Inc2_3,Inc2_4,Soc3_1,Soc3_2,Soc3_3,Soc3_4,Soc3_5,Soc3_6,Soc3_7,Soc3_8,Soc3_9,Soc3_10,Soc3_11,Soc3_12,Soc3_13,Soc3_14,Ami5)
b <- b %>%
  select(-Soc3_avg) #you can remove an object by doing that
b <- b %>%
  select(-Soc3_3,-Soc3_7,-Soc3_14,-Soc3_9,-Soc3_11,-Soc3_12,-Soc3_13)
b <- b %>%
  select(-Soc3_2,-Soc3_10)
b <- b %>%
  select(-Soc3_10_rec,-Soc3_2_rec)
H5.3 <- b %>%
  select(Sex, Inc5_1, Inc5_2, Inc5_3, Inc5_4, Inc5_5, Inc5_6, Inc5_7)
H5.3 <- H5.3 %>%
  select(-Inc5_7)
H5.3 <- a %>%
  select(Sex, Inc5_1, Inc5_2, Inc5_3, Inc5_4, Inc5_5, Inc5_6, Inc5_7)