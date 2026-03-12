#data import
library(readxl)
data <- read_excel("data.xlsx")
data
str(data)

#1.	Rozdelenie súboru, či je podľa pohlavia a veku štatisticky významný rozdiel, keď si určím p  < 0,05

df <- df %>%
  mutate(
    Z_M = factor(Z_M),
    pohlavie = factor(pohlavie),
    vek = as.numeric(vek)
  )

tab_sex <- table(df$Z_M, df$pohlavie)
tab_sex

sex_test <- fisher.test(tab_sex)
sex_test # no difference between male and female within Z_M groups


shap <- df %>% group_by(Z_M) %>% summarise(p_shapiro = shapiro.test(vek)$p.value)
shap #data normally distributed - t.test for testing diffs between ages

t.test(vek ~ Z_M, data = df)


tab <- table(df$Z_M, df$grading)
tab

fisher.test(tab)
prop.table(tab, margin = 2)

#do one more test, wher you split it by gender



#2. Význam jednotlivých klinických príznakov, to znamená, že pacienti, ktorí nám
#zomreli mali MTS a MTS v pečeni, to je druhá tabuľka - čiže či je výskyt daných
#príznakov štatisticky významný.

tab <- table(df$Z_M, df$MTS)
tab

fisher.test(tab)

tab <- table(df$Z_M, df$MTS_pecen)
tab

fisher.test(tab)

tab <- table(df$Z_M, df$bolest)
tab

fisher.test(tab)

tab <- table(df$Z_M, df$kl_priznaky)
tab

fisher.test(tab)

tab <- table(df$Z_M, df$hnacky)
tab

fisher.test(tab)

tab <- table(df$Z_M, df$flush)
tab

fisher.test(tab)



#3. Zhodnotenie jednotlivých biochemických parametrov - t.j. 3 tabuľka, význam
#hladín jednotlivých parametrov, z dôvodu 5-ročného prežívania. Bolo by super,
#keby sa použili Kaplanove-Meierove krivky prežitia podľa Gradingu 1, 2, 3 a jednotlivých
#parametrov v skupine mrtvych pacientov a to 5-HT, 5-HIAA, CgA, NSE a NT-proBNP.
#-CAN NOT BE PERFORMED WITHOUT A "TIME TO EVENT (DEATH)" COLUMN - SKIPPED

#4.	Taktež overiť korelácie medzi premennými: vek, grading, CgA, NSE, 5-HT a 5-HIAA
cor_data <- data %>% 
  select(vek, grading, CgA, NSE, HT_serotonin, HIAA)

library(corrplot)

SigTest <- cor.mtest(cor_data, conf.level = .95)
SigTest

d.cor.matrix <- cor_data %>% 
  na.omit() %>% 
  cor()

corrplot(d.cor.matrix,
         type="upper",
         method = "ellipse",
         order = "original",
         diag = TRUE,
         tl.cex = 0.75,
         tl.offset = 1,
         tl.col = "black",
         p.mat = SigTest$p, sig.level = .05, insig = "label_sig", pch.col = "white", pch.cex = 1.5)


