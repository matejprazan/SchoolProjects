kolo <- read.csv('/Users/matejprazan/Coding/MFF_R/statistika/statistika_data/dopracenakole.csv',sep = ";", header = TRUE, stringsAsFactors = FALSE)

set.seed(22181801);
n <- sample(10000:15000, size=1);
indexy <- sample(1:nrow(kolo), size=n);
DATA <- kolo[indexy,]

length(unique(DATA$celk_vzdal))

# 1. Vhodné statistické charakteristiky a grafy popisující veličinu DATA$celk_vzdal

#----------------základní údaje o datech----------------
n  #počet pozorování
summary(DATA$celk_vzdal)
round(sd(DATA$celk_vzdal),2)  #směrodatná odchylka
round(var(DATA$celk_vzdal),2) #výběrový rozptyl
round(IQR(DATA$celk_vzdal),2) #mezikvartilové rozpětí
(rozsah <- max(DATA$celk_vzdal)-min(DATA$celk_vzdal))
(prumer <- mean(DATA$celk_vzdal))


#-----------------základní grafy------------------
hist(DATA$celk_vzdal,
     main="Rozdělení celkové ujeté vzdálenosti",
     breaks = seq(0, max(DATA$celk_vzdal)+50, by = 50),
     xlab = "Celková vzdálenost v km (po 50km)",
     ylab = "Relativní četnost",
     col = "lightblue",
     prob = TRUE)
lines(density(DATA$celk_vzdal), col = "red", lwd = 1)

boxplot(DATA$celk_vzdal, ylab = "Počet najetých km", main = "Boxplot celkové ujeté vzdálenosti")

qqnorm(DATA$celk_vzdal, 
       main = "QQ-plot celkové ujeté vzdálenosti", 
       xlab = "Teoretické kvantily", 
       ylab = "Pozorované kvantily", 
       col = "blue", 
       pch = 19)
qqline(DATA$celk_vzdal, col = "red", lwd = 2)



# 2. Bodový a intervalový odhad pro 90% kvantil celkové vzdálenosti

#-------------bodový odhad 90% kvantilu--------------
(q90 <- quantile(DATA$celk_vzdal, 0.9)) #jednoduchý odhad z ECDF
plot(ecdf(DATA$celk_vzdal), main = "Empirická distribuční funkce celkové vzdálenosti")

#------------intervalový odhad 90% kvantilu-------------
alpha <- 0.05  #budeme tvořit 95% interval spolehlivosti
celk_vzdal_sorted <- sort(DATA$celk_vzdal)
p <- 0.9
spodni_index <- qbinom(alpha/2, n, p) + 1
horni_index <- qbinom(alpha/2, n, p, lower.tail = FALSE)
spodni_index
horni_index 

spodni_hodnota <- celk_vzdal_sorted[spodni_index]
horni_hodnota <- celk_vzdal_sorted[horni_index]

c(spodni_hodnota, horni_hodnota) #to je náš výsledný interval

# Graf
plot(ecdf(celk_vzdal_sorted), main="ECDF s odhadem 90% kvantilu",
     xlab="Kilometry", ylab="Empirická CDF", xlim = c(0,1000))
abline(v=q90, col="red", lwd=1, lty=2)               # bodový odhad kvantilu
abline(v=c(spodni_hodnota, horni_hodnota), col="blue", lwd=0.5)   # intervalový odhad
legend("bottomright", legend=c("bodový odhad", "95% intervalový odhad"),
       col=c("red","blue"), lwd=2, lty=c(2,1))


# 3. Testování hypotézy, že střední hodnota celk. vzdálenosti je menší než 220 km (bodový a intervalový odhad)

# mu := střední hodnota celk. vzdálenosti
# H_0: mu >= 220 = m_0
# H_1: mu < 220 = m_0

#-------------bodový odhad střední hodnoty--------------
prumer_celk_vzdal <-  mean(DATA$celk_vzdal)
round(prumer_celk_vzdal, digits = 2)


#------------intervalový odhad střední hodnoty-------------
(s <-  sd(DATA$celk_vzdal))
alpha
#testová statistika: (prumer - mu_0)/(s/sqrt(n)) -----> N(0,1) v distribuci
(t_crit <- qt(1 - alpha, df = n - 1))

horni_hodnota_mu <- prumer_celk_vzdal + t_crit * s / sqrt(n)
t.stat <- (prumer_celk_vzdal-220)/(s/sqrt(n))
t.stat #hodnota testovane statistiky
(p_t.stat <- pt(t.stat, df = n-1)) #p-hodnota
round(c(-Inf, horni_hodnota_mu),2)

#nebo taky
t.vsi <- t.test(DATA$celk_vzdal, mu = 220, alternative = "less")
t.vsi$statistic
t.vsi$p.value
round(t.vsi$conf.int, 2)

#Zamítám nulovou hypotézu

hist(DATA$celk_vzdal,
     main="Rozdělení celkové ujeté vzdálenosti s průměrem a klíčovou hodnotou",
     breaks = seq(0, max(DATA$celk_vzdal)+50, by = 50),
     xlab = "Celková vzdálenost v km (po 50km)",
     ylab = "Relativní četnost",
     col = "lightblue",
     prob = TRUE,
     xlim = c(0,1000))
lines(density(DATA$celk_vzdal), col = "red", lwd = 1)
abline(v = prumer, col="blue", lwd=1)  # průměr
abline(v=220, col="green", lwd=1, lty = 2)
legend("bottomright", legend=c("220", "Výběrový průměr"),
       col=c("green","blue"), lwd=2, lty=c(2,1))

# 4. Jak se změní odhad v 3., když budu zvažovat pouze účastníky z Olomouce

DATA_olomouc <- subset(DATA, mesto == "Olomouc")
(n_olo <- length(unique(DATA_olomouc$celk_vzdal)))
(s_olo <- sd(DATA_olomouc$celk_vzdal))
(t_crit_olo <- qt(1 - alpha, df = n_olo - 1))
(t_olo <- t.test(DATA_olomouc$celk_vzdal, mu = 220, alternative = "less"))
round(t_olo$conf.int, 2)

(prumer_olo <- mean(DATA_olomouc$celk_vzdal))

#Nemohu zamítnout nulovou hypotézu, 220 leží v CI

hist(DATA_olomouc$celk_vzdal,
     main="Rozdělení celk_vzdal olomouckých subjektů s průměrem a klíčovou hodnotou",
     breaks = seq(0, max(DATA_olomouc$celk_vzdal)+30, by = 30),
     xlab = "Celková vzdálenost v km (po 30km)",
     ylab = "Relativní četnost",
     col = "lightblue",
     prob = TRUE,
     xlim = c(0,1000))
lines(density(DATA_olomouc$celk_vzdal), col = "red", lwd = 1)
abline(v = prumer_olo, col="orange", lwd=1)  # průměr
abline(v=220, col="green", lwd=1, lty = 2)
legend("topright", legend=c("220", "Výběrový průměr olomouckých"),
       col=c("green","orange"), lwd=2, lty=c(2,1))

# 5. Zaměříme se na podíl cest na kole. Potvrzují data domněnku, že lidé mají více než 85% podíl cest na kole?

# p:= podíl lidí s podílem cest na kole větším než 85 %
#H_0: p <= 0.5 = p_0
#H_1: p > 0.5 = p_0

#-------------bodový odhad podílu lidí, co to splňují--------------
p0 <- 0.5 #kriticka hodnota
(p_hat <- mean(DATA$podil_cest_na_kole > 0.85))


#------------intervalový odhad podílu lidí, co to splňují-------------

#Zavedu novou náhodnou veličinu, W_i = 1, pokud má subjekt i poměr cest na kole > 0.85 (0 jinak)
#Jde o alternativní rozdělení s parametrem p, ten bodově odhadnu jako průměr W_i = p_hat

(pocet_uspechu <- sum(DATA$podil_cest_na_kole > 0.85))
(n <- n - sum(DATA$podil_cest_na_kole == 0.85)) #vyhodím ty, kteří poměr přesně 0.85
(zcrit <- qnorm(1-alpha))  #kritická hodnota
(Z <- (pocet_uspechu-n/2)/sqrt(n/4))
(1-pnorm(Z)) #p-hodnota 
p_hat-qnorm(1-alpha)/sqrt(4*n)
prop.test(pocet_uspechu, n, p = 1/2, correct = FALSE, conf.level = 0.9)

#Zamítám nulovou hypotézu, 0.5 leží mimo CI (tedy leží v kritickém oboru)


x_vals <- seq(-5, 5, length = 1000)
y_vals <- dnorm(x_vals)

plot(x_vals, y_vals, type = "l", lwd = 2,
     main = "Jednostranný znaménkový test",
     xlab = "Hodnota Z", ylab = "Hustota",
     col = "black")
abline(v = zcrit, col = "red", lwd = 2, lty = 2)
abline(v = Z, col = "blue", lwd = 2)
legend("topright",
       legend = c("kritická hodnota", "z_n pozorovaná hodnota"),
       col = c("red", "blue"),
       lwd = 2, lty = c(2, 1))




