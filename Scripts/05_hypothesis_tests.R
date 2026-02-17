run_test <- function(var1, var2) {
  tab <- table(var1, var2)
  list(
    table = tab,
    chi2 = chisq.test(tab),
    cramer = questionr::cramer.v(tab)
  )
}
# H1: Gender × Cyberbullying
H1 <- run_test(b$Sex, b$Num6)
H1

# H2: Gender × Online bullying
H2 <- run_test(b$Sex, b$Num7)
H2

# H3: Gender × physical abuse
H3 <- run_test(b$Sex, b$Inc1_sum)
H3

# H4: Gender × Confiding in adults
H4 <- run_test(a$Sex, a$Adu_sum)
H4

# H5: Gender × feeling unsafe in certain people in school
H5 <- run_test(a$Sex, a$Inc4)
H5

# H6: Gender × feeling unsafe in certain people in class
H6 <- run_test(a$Sex, a$Inc5)
H6

# H7: Gender × feeling unsafe in certain places of school
H7_1 <- run_test(b$Sex, b$Inc5_1)
H7_1
H7_2 <- run_test(b$Sex, b$Inc5_2)
H7_2
H7_3 <- run_test(b$Sex, b$Inc5_3)
H7_3
H7_4 <- run_test(b$Sex, b$Inc5_4)
H7_4
H7_5 <- run_test(b$Sex, b$Inc5_5)
H7_5
H7_6 <- run_test(b$Sex, b$Inc5_6)
H7_6
H7_7 <- run_test(b$Sex, b$Inc5_7)
H7_7

# H8: Gender × Social relationship index
H8 <- run_test(b$Sex, b$Soc3_avg_grouped)
