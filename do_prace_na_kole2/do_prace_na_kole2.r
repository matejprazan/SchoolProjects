kolo <- read.csv('/Users/matejprazan/Coding/MFF_R/statistika/statistika_data/dopracenakole.csv',sep = ";", header = TRUE, stringsAsFactors = FALSE)

set.seed(22181801);
n <- sample(10000:15000, size=1);
indexy <- sample(1:nrow(kolo), size=n);
DATA <- kolo[indexy,]

alpha <- 0.05

# ----------------------------------Úlohy číslo 2----------------------------------


#1. Dá se říct, že účastníci v Olomouci mají (v nějakém smyslu) vyšší podíl cest na kole než účastníci v Plzni?

DATA_olomouc <- subset(DATA, mesto == "Olomouc")
DATA_plzen <- subset(DATA, mesto == "Plzeň")
(n <- nrow(DATA_olomouc))
(m <- nrow(DATA_plzen))

(t_test1 <- t.test(DATA_olomouc$podil_cest_na_kole,
       DATA_plzen$podil_cest_na_kole,
       mu = 0,
       alternative = "greater",
       conf.level = 0.95))
t_nm <- t_test1$statistic


(t_crit <- qt(1 - alpha, df = 1405.7)) #kritická hodnota t-testu
1 - pt(t_nm, df = 1405.7) #p-hodnota

t_crit - qnorm(1 - alpha)


#graficky
hist(DATA_olomouc$podil_cest_na_kole,
     col = rgb(0, 0, 1, 0.4),
     border = "blue",
     main = "Histogramy poměrů cest na kole",
     xlab = "Hodnota",
     ylab = "Hustota",
     prob = TRUE)

hist(DATA_plzen$podil_cest_na_kole,
     col = rgb(1, 0, 0, 0.4),
     border = "red",
     prob = TRUE,
     add = TRUE)

abline(v = mean(DATA_olomouc$podil_cest_na_kole), col = "blue", lwd = 2, lty = 2)
abline(v = mean(DATA_plzen$podil_cest_na_kole), col = "red",  lwd = 2, lty = 2)

legend("topleft",
      legend = c("Olomouc", "Plzeň", "Průměr Olomouc", "Průměr Plzeň"),
      col = c("blue", "red" ,"blue", "red"),
      lty = c(1, 1, 2, 2),
      lwd = c(10,10,2,2),
      bty = "n")

#2. Liší se rozdělení celkové vzdálenosti mezi Plzní a Olomoucí?

(ks_test2 <- ks.test(DATA_olomouc$celk_vzdal,
                    DATA_plzen$celk_vzdal,
                    alternative = "two.sided",
                    exact = FALSE)) 


KS_distribucni <- function(z, terms=100) {
  sum_k <- sapply(1:terms, function(k) (-1)^(k-1) * exp(-2*k^2*z^2))
  1 - 2 * sum(sum_k)
}


(z <- ks_test2$statistic * sqrt(n * m / (n + m))) #testová statistika * faktor
p_ks <- 1 - KS_distribucni(z) #p-hodnota
p_ks


#graficky
br <- pretty(range(c(DATA_olomouc$celk_vzdal,DATA_plzen$celk_vzdal)), n = 40)

hist(DATA_olomouc$celk_vzdal,
     col = rgb(0, 0, 1, 0.4),
     border = "blue",
     main = "Histogramy celkových ujetých vzdáleností v Olomouci a Plzni",
     xlab = "Hodnota",
     ylab = "Hustota",
     prob = TRUE,
     breaks = br)

hist(DATA_plzen$celk_vzdal,
     col = rgb(1, 0, 0, 0.4),
     border = "red",
     prob = TRUE,
     add = TRUE,
     breaks = br)

legend("topright",
       legend = c("Olomouc", "Plzeň"),
       col = c("blue", "red"),
       lwd = c(2,2),
       bty = "n")

#3. Dá se říct, že pravděpodobnost účasti ženy se v daných dvou městech liší?
#Tuto úlohu budu řešit přes podíl šancí (dvouvýběrový rozdíl pstí pro binární data)
#H_0: p1_x = p2_x (resp. o_x = 1)
#H_1: p1_x != p2_x (resp. o_x != 1)

(p1 <- mean(DATA_olomouc$pohlavi == "zena")) #odhad p1_x
(p2 <- mean(DATA_plzen$pohlavi == "zena")) #odhad p2_x
(o_hat <- (p1/(1-p1))/(p2/(1-p2))) #testová statistika
#o_x = 1

V_0_hat <- 1/(n*p1) + 1/(n*(1-p1)) + 1/(m*p2) + 1/(m*(1-p2))
V_0_hat

(o_n <- log(o_hat)/sqrt(V_0_hat))
(crit <- qnorm(1-alpha/2)) #kritická hodnota

#Zamítám H_0, testová statistika o_n > crit
p_3 <- 2*(1-pnorm(abs(o_n)))
p_3
#P-hodnota je menší než 0.05, zamítám na hladině alpha = 0.05

c(log(o_hat)-sqrt(V_0_hat)*crit, log(o_hat)+sqrt(V_0_hat)*crit) #interval spolehlivosti pro log(o_x)
c(o_hat*exp(-sqrt(V_0_hat)*crit), o_hat*exp(sqrt(V_0_hat)*crit)) #interval spolehlivosti pro o_x

#graficky
tab <- rbind(
  Olomouc = table(factor(DATA_olomouc$pohlavi, levels = c("zena","muz"))),
  Plzeň   = table(factor(DATA_plzen$pohlavi, levels = c("zena","muz")))
)
par(xpd = TRUE)
barplot(t(tab), 
        beside = FALSE, 
        col = c("pink", "lightblue"), 
        main = "Účast mužů a žen v Olomouci a Plzni",
        ylab = "Počet osob")

legend("bottom", inset = -0.15,     # posune legendu dolů mimo plochu
       legend = c("ženy", "muži"),
       fill = c("pink", "lightblue"),
       horiz = TRUE)
par(xpd = FALSE)



#4D. Na základě výše uvedených výsledků otestujte, že rozptyl celkové vzdálenosti je stejný v Plzni a v Olomouci.
# Máme testovou statistiku Z_n=(F_n-1)/sqrt(V_0/n), kde V_0 = (xspic -1) + lambda(yspic-1), asymptoticky jde k N(0,1)
# a F_n=(S_X/S_Y)^2

# H_0: sigma_X = sigma_Y
# H_1: sigma_X != sigma_Y
alpha <- 0.05

(xprumer <- mean(DATA_olomouc$celk_vzdal))
(yprumer <- mean(DATA_plzen$celk_vzdal))
(xvar <- var(DATA_olomouc$celk_vzdal))
(yvar <- var(DATA_plzen$celk_vzdal))
(F_n <- xvar/yvar)

lambda <- n/m
(xspic <- sum((DATA_olomouc$celk_vzdal-xprumer)^4)/(n*(xvar)^2))
(yspic <- sum((DATA_plzen$celk_vzdal-yprumer)^4)/(m*(yvar)^2))
V_0 <- (xspic - 1) + lambda * (yspic - 1)

(Z_n <- (F_n - 1)/sqrt(V_0/n))
(u_krit <- qnorm(1-alpha/2))
(p <- 2*(1-pnorm(abs(Z_n))))

c(F_n - sqrt(V_0/n)*u_krit,F_n + sqrt(V_0/n)*u_krit)
#p-hodnota vyšla 0.8, na hladině alpha nezamítám
#nemám dostatek důkazů, že by rozptyl celkové vzdálenosti byl různý v Olomouci a v Plzni
