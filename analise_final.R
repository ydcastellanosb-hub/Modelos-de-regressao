# =================================================================
# Regressão beta vs. regressão linear: pontuação genérica do Saber Pro
# M0: MQO | M1: beta com precisão constante | M2: beta com precisão variável
# M0h: normal com variância variável (concorrente direto de M2)
# Base: código da dupla. Marcas: [Cn] correção | [An] acréscimo (lista no chat).
# =================================================================
library(readxl)
library(lmtest)
library(splines)                                    # [A10] splines (seção de sensibilidade)
set.seed(2026)

# [C1] Lê o arquivo pelo nome, na pasta do script. Só se não achar, abre a janela
# para escolher (file.choose() não funciona fora do RStudio e impede a reprodução).
arquivo <- "RESULTADO_2020_2025_Muestra.xlsx"
if (!file.exists(arquivo)) {
  arquivo <- file.choose()
  setwd(dirname(arquivo))
}
dir.create("figures", showWarnings = FALSE)
dir.create("tabelas", showWarnings = FALSE)
dados <- as.data.frame(read_excel(arquivo))
nrow(dados)                                         # [A1] artigo: 1.874
table(dados$Estado_Graduacion, useNA = "ifany")     # [A1] 1.745 formados e 129 não

dados <- dados[dados$Estado_Graduacion %in% "Graduou", ]   # [C2] %in% em vez de ==

# [C3] nomes completos das áreas, sem abreviação e com maiúsculas padronizadas
faculdades <- c(
  "LICENCIATURA EN CIENCIAS NATURALES Y EDUCACION AMBIENTAL"  = "Ciências da Educação",
  "LICENCIATURA EN CIENCIAS SOCIALES"                         = "Ciências da Educação",
  "LICENCIATURA EN EDUCACIÓN ARTISTICA"                       = "Ciências da Educação",
  "LICENCIATURA EN EDUCACION FISICA, RECREACION Y DEPORTES"   = "Ciências da Educação",
  "LICENCIATURA EN EDUCACIÓN INFANTIL"                        = "Ciências da Educação",
  "LICENCIATURA EN LENGUAS EXTRANJERAS CON ENFASIS EN INGLES" = "Ciências da Educação",
  "LICENCIATURA EN MATEMATICAS"                               = "Ciências da Educação",
  "LICENCIATURA EN LITERATURA Y LENGUA CASTELLANA"            = "Ciências da Educação",
  "LICENCIATURA LITERATURA Y LENGUA CASTELLANA"               = "Ciências da Educação",
  "MEDICINA"                                                  = "Ciências da Saúde",
  "ENFERMERIA"                                                = "Ciências da Saúde",
  "SEGURIDAD Y SALUD EN EL TRABAJO"                           = "Segurança e Saúde no Trabalho",
  "ADMINISTRACION DE EMPRESAS"                                = "Ciências Econômicas e Administrativas",
  "ADMINISTRACION FINANCIERA"                                 = "Ciências Econômicas e Administrativas",
  "ADMINISTRACION TURISTICA Y HOTELERA"                       = "Ciências Econômicas e Administrativas",
  "ECONOMIA"                                                  = "Ciências Econômicas e Administrativas",
  "NEGOCIOS INTERNACIONALES"                                  = "Ciências Econômicas e Administrativas",
  "MEDICINA VETERINARIA Y ZOOTECNIA"                          = "Ciências Agrárias, Exatas e Engenharias",
  "ARTES PLASTICAS Y VISUALES"                                = "Ciências Humanas e Artes",
  "CIENCIA POLITICA"                                          = "Ciências Humanas e Artes",
  "COMUNICACION SOCIAL Y PERIODISMO"                          = "Ciências Humanas e Artes",
  "DERECHO"                                                   = "Ciências Humanas e Artes",
  "HISTORIA"                                                  = "Ciências Humanas e Artes",
  "SOCIOLOGIA"                                                = "Ciências Humanas e Artes",
  "BIOLOGIA"                                                  = "Ciências Agrárias, Exatas e Engenharias",
  "MATEMATICAS CON ENFASIS EN ESTADISTICA"                    = "Ciências Agrárias, Exatas e Engenharias",
  "INGENIERIA AGRONOMICA"                                     = "Ciências Agrárias, Exatas e Engenharias",
  "INGENIERIA AGROINDUSTRIAL"                                 = "Ciências Agrárias, Exatas e Engenharias",
  "INGENIERIA EN AGROECOLOGIA"                                = "Ciências Agrárias, Exatas e Engenharias",
  "INGENIERIA FORESTAL"                                       = "Ciências Agrárias, Exatas e Engenharias",
  "ARQUITECTURA"                                              = "Ciências Agrárias, Exatas e Engenharias",
  "INGENIERIA DE SISTEMAS"                                    = "Ciências Agrárias, Exatas e Engenharias"   )
area_de <- function(curso) unname(faculdades[trimws(curso)])

# [C4] Ordem fixa dos grupos (a 1ª é a referência). Com factor() a ordem é alfabética
# e depende do idioma do computador: as tabelas podiam sair em ordens diferentes.
areas <- c("Ciências da Educação", "Segurança e Saúde no Trabalho",
           "Ciências Econômicas e Administrativas", "Ciências Agrárias, Exatas e Engenharias",
           "Ciências Humanas e Artes", "Ciências da Saúde")
stopifnot(all(faculdades %in% areas))               # [C5] pega erro de digitação nos rótulos
# [C5] Curso que não está na lista vira NA e o na.omit() o apagaria sem avisar: parar aqui
sem_area <- unique(dados$Curso[is.na(area_de(dados$Curso))])
if (length(sem_area) > 0) stop("Curso sem área em 'faculdades': ", paste(sem_area, collapse = "; "))

# [A2] Faculdade de cada curso (site da UT). As 5 faculdades científico-tecnológicas
# foram reunidas em uma área; o teste da seção de ajuste confere que isso não perde nada.
fac_area <- c("Ciências da Educação"                  = "Facultad de Ciencias de la Educación",
              "Segurança e Saúde no Trabalho"         = "Instituto de Educación a Distancia (IDEAD)",
              "Ciências Econômicas e Administrativas" = "Facultad de Ciencias Económicas y Administrativas",
              "Ciências Humanas e Artes"              = "Facultad de Ciencias Humanas y Artes",
              "Ciências da Saúde"                     = "Facultad de Ciencias de la Salud")
fac_agr <- c("MEDICINA VETERINARIA Y ZOOTECNIA"       = "Facultad de Medicina Veterinaria y Zootecnia",
             "INGENIERIA AGRONOMICA"                  = "Facultad de Ingeniería Agronómica",
             "INGENIERIA AGROINDUSTRIAL"              = "Facultad de Ingeniería Agronómica",
             "INGENIERIA EN AGROECOLOGIA"             = "Facultad de Ingeniería Agronómica",
             "INGENIERIA FORESTAL"                    = "Facultad de Ingeniería Forestal",
             "BIOLOGIA"                               = "Facultad de Ciencias",
             "MATEMATICAS CON ENFASIS EN ESTADISTICA" = "Facultad de Ciencias",
             "ARQUITECTURA"                           = "Facultad de Ciencias del Hábitat, Diseño e Infraestructura",
             "INGENIERIA DE SISTEMAS"                 = "Facultad de Ciencias del Hábitat, Diseño e Infraestructura")
faculdade_de <- function(curso) {
  a <- area_de(curso)
  unname(ifelse(a == "Ciências Agrárias, Exatas e Engenharias", fac_agr[trimws(curso)], fac_area[a]))
}
niveis_fac <- unique(c(fac_area[1:3], fac_agr, fac_area[4:5]))

# [A1] Números citados no artigo que o código não calculava
table(dados$Estrato, useNA = "ifany")               # estratos 4 a 6: 20 (o artigo diz 21)
sum(dados$TotalSemestre - dados$Duracion_Curso < 0, na.rm = TRUE)   # 24 atrasos negativos
# mesma licenciatura escrita de dois jeitos no banco
curso_unif <- sub("^LICENCIATURA LITERATURA", "LICENCIATURA EN LITERATURA", trimws(dados$Curso))
tab_cursos <- aggregate(n ~ curso + Modalidad + faculdade + area, FUN = sum,
                        data = data.frame(curso = curso_unif, Modalidad = dados$Modalidad,
                                          faculdade = faculdade_de(dados$Curso),
                                          area = area_de(dados$Curso), n = 1))
tab_cursos <- tab_cursos[order(match(tab_cursos$area, areas), tab_cursos$faculdade, -tab_cursos$n), ]
print(tab_cursos, row.names = FALSE)
length(unique(tab_cursos$curso))                    # número de cursos: 30 (o artigo diz 25)
write.csv(tab_cursos, "tabelas/cursos.csv", row.names = FALSE)

d <- data.frame(
  saberpro   = dados$SABERPRO,
  modalidade = factor(dados$Modalidad, levels = c("PRESENCIAL", "DISTANCIA"),
                      labels = c("Presencial", "Distância")),
  area       = factor(area_de(dados$Curso), levels = areas),                     # [C4]
  faculdade  = factor(faculdade_de(dados$Curso), levels = niveis_fac),           # [A2]
  estrato    = factor(pmin(dados$Estrato, 3), levels = 1:3, labels = c("1", "2", "3+")),
  idade      = dados$Edad,
  zona       = factor(dados$ZONA_RESIDENCIA, levels = c("URBANA", "RURAL"),
                      labels = c("Urbana", "Rural")),
  genero     = factor(dados$GENERO, levels = c("F", "M"), labels = c("Feminino", "Masculino")),
  atraso     = pmax(0, dados$TotalSemestre - dados$Duracion_Curso),
  programa_cat = paste(curso_unif, dados$Modalidad, dados$Centro_atencion_tutorial)  # [A10]
)
table(d$area, useNA = "ifany")
d <- na.omit(d)
n <- nrow(d); n
cat("Linhas descartadas por NA:", nrow(dados) - n, "\n")                        # [C5]
d$y <- d$saberpro / 300
range(d$y)

############Análise exploratória
d <- droplevels(d)
resumo <- function(x) c(n = length(x), media = mean(x), dp = sd(x), mediana = median(x))
resumo_grupo <- function(v) t(sapply(split(d$saberpro, d[[v]]), resumo))


desc <- rbind(Total = resumo(d$saberpro),
              do.call(rbind, lapply(c("modalidade", "area", "estrato", "zona", "genero"),
                                    resumo_grupo)))
round(desc, 1)
write.csv(round(desc, 2), "tabelas/descritiva.csv")


summary(d[, c("saberpro", "idade", "atraso")])


atraso_cat <- cut(d$atraso, c(-Inf, 0, 1, 2, 4, Inf), labels = c("0", "1", "2", "3-4", "5+"))
desc_atraso <- t(sapply(split(d$saberpro, atraso_cat), resumo))
round(desc_atraso, 1)
write.csv(round(desc_atraso, 2), "tabelas/descritiva_atraso.csv")


tab_area_mod <- table(d$area, d$modalidade)
tab_area_mod
round(tapply(d$saberpro, list(d$area, d$modalidade), mean), 1)
write.csv(tab_area_mod, "tabelas/area_modalidade.csv")


# [C6] rótulos do gráfico com o nome completo das áreas, quebrado em duas linhas
rotulos_area <- sapply(levels(d$area), function(s) paste(strwrap(s, 22), collapse = "\n"))

pdf("figures/eda.pdf", width = 10, height = 7.5)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 2, 1))
hist(d$saberpro, breaks = 30, col = "grey80", border = "white", main = "(a)",
     xlab = "Saber Pro (pontos)", ylab = "Frequência")
par(mar = c(4.5, 9.5, 2, 1))
boxplot(saberpro ~ area, data = d, horizontal = TRUE, las = 1, col = "grey85", cex.axis = .8,
        names = rotulos_area[levels(d$area)], main = "(b)", xlab = "Saber Pro (pontos)", ylab = "")
par(mar = c(4.5, 4.5, 2, 1))
boxplot(saberpro ~ modalidade + estrato, data = d, col = c("grey90", "grey60"),
        names = paste0(c("P", "D"), rep(levels(d$estrato), each = 2)),
        main = "(c)", xlab = "Modalidade (P/D) e estrato", ylab = "Saber Pro (pontos)")
plot(jitter(d$atraso, .6), d$saberpro, pch = 20, cex = .5, col = "grey40", main = "(d)",
     xlab = "Semestres de atraso", ylab = "Saber Pro (pontos)")
lines(lowess(d$atraso, d$saberpro), lwd = 2)
dev.off()



#################Regressão beta por máxima verossimilhança
beta_reg <- function(f_media, f_prec = ~ 1, data) {
  X <- model.matrix(f_media, data); Z <- model.matrix(f_prec, data)
  y <- model.response(model.frame(f_media, data))
  p <- ncol(X); q <- ncol(Z)
  loglik <- function(th) {
    mu <- plogis(X %*% th[1:p]); phi <- exp(Z %*% th[p + 1:q])
    val <- sum(dbeta(y, mu * phi, (1 - mu) * phi, log = TRUE))
    if (is.finite(val)) val else -1e10             # evita NaN em passos extremos do otimizador
  }
  escore <- function(th) {                         # gradiente analítico
    mu <- as.vector(plogis(X %*% th[1:p])); phi <- as.vector(exp(Z %*% th[p + 1:q]))
    ys <- log(y / (1 - y)); mus <- digamma(mu * phi) - digamma((1 - mu) * phi)
    ud <- log(1 - y) - digamma((1 - mu) * phi) + digamma(phi)
    c(t(X) %*% (phi * (ys - mus) * mu * (1 - mu)),
      t(Z) %*% (phi * (mu * (ys - mus) + ud)))
  }
  # valores iniciais: MQO de logit(y) (Ferrari e Cribari-Neto, 2004)
  b0 <- coef(lm.fit(X, qlogis(y)))
  mu0 <- as.vector(plogis(X %*% b0))
  phi0 <- mean(mu0 * (1 - mu0) / var(y - mu0)) - 1
  th0 <- c(b0, log(max(phi0, 1)), rep(0, q - 1))
  opt <- optim(th0, function(t) -loglik(t), function(t) -escore(t),
               method = "BFGS", control = list(maxit = 1000, reltol = 1e-12))
  if (opt$convergence != 0) warning("beta_reg: o otimizador não convergiu")
  H <- optimHess(opt$par, function(t) -loglik(t), function(t) -escore(t))
  V <- tryCatch(solve(H), error = function(e)
    stop("beta_reg: matriz de informação singular; verifique grupos com poucas observações"))
  nomes <- c(colnames(X), paste0("(phi)_", colnames(Z)))
  names(opt$par) <- nomes; dimnames(V) <- list(nomes, nomes)
  th <- opt$par
  mu <- as.vector(plogis(X %*% th[1:p])); phi <- as.vector(exp(Z %*% th[p + 1:q]))
  structure(list(coef = th, vcov = V, logLik = -opt$value, k = p + q, p = p, q = q,
                 mu = mu, phi = phi, y = y, X = X, Z = Z, conv = opt$convergence,
                 f_media = f_media, f_prec = f_prec,
                 pseudoR2 = cor(qlogis(y), X %*% th[1:p])^2), class = "beta_reg")
}
tabela_coef <- function(fit) {
  se <- sqrt(diag(fit$vcov)); z <- fit$coef / se
  data.frame(est = fit$coef, ep = se, z = z, p = 2 * pnorm(-abs(z)),
             li = fit$coef - 1.96 * se, ls = fit$coef + 1.96 * se)
}
predict_beta <- function(fit, newdata) {
  X <- model.matrix(delete.response(terms(fit$f_media)), newdata)
  plogis(X %*% fit$coef[1:fit$p])
}
res_quantil <- function(fit) qnorm(pbeta(fit$y, fit$mu * fit$phi, (1 - fit$mu) * fit$phi))
# [A8] contribuição de cada observação para o escore (usada na distância de Cook)
escore_obs <- function(fit) {
  mu <- fit$mu; phi <- fit$phi; y <- fit$y
  ys <- log(y / (1 - y)); mus <- digamma(mu * phi) - digamma((1 - mu) * phi)
  ud <- log(1 - y) - digamma((1 - mu) * phi) + digamma(phi)
  cbind(fit$X * (phi * (ys - mus) * mu * (1 - mu)), fit$Z * (phi * (mu * (ys - mus) + ud)))
}
# [A3] M0h: regressão normal com variância variável, log(sigma_i) = z_i' delta, por máxima
# verossimilhança. Separa o ganho de modelar a dispersão do ganho de usar a beta.
normal_het <- function(f_media, f_prec, data) {
  X <- model.matrix(f_media, data); Z <- model.matrix(f_prec, data)
  y <- model.response(model.frame(f_media, data)); p <- ncol(X); q <- ncol(Z)
  nll <- function(th) -sum(dnorm(y, X %*% th[1:p], exp(Z %*% th[p + 1:q]), log = TRUE))
  ngr <- function(th) {
    r <- as.vector(y - X %*% th[1:p]); s2 <- as.vector(exp(2 * Z %*% th[p + 1:q]))
    -c(t(X) %*% (r / s2), t(Z) %*% (r^2 / s2 - 1))
  }
  ols <- lm.fit(X, y)
  th0 <- c(ols$coefficients, log(sqrt(mean(ols$residuals^2))), rep(0, q - 1))
  opt <- optim(th0, nll, ngr, method = "BFGS", control = list(maxit = 1000, reltol = 1e-12))
  if (opt$convergence != 0) warning("normal_het: o otimizador não convergiu")
  nomes <- c(colnames(X), paste0("(sigma)_", colnames(Z)))
  V <- solve(optimHess(opt$par, nll, ngr)); dimnames(V) <- list(nomes, nomes)
  names(opt$par) <- nomes
  list(coef = opt$par, vcov = V, logLik = -opt$value, k = p + q, p = p, q = q,
       mu = as.vector(X %*% opt$par[1:p]), sigma = as.vector(exp(Z %*% opt$par[p + 1:q])),
       f_media = f_media, f_prec = f_prec)
}


###############Ajuste dos modelos

f_media <- y ~ modalidade + area + estrato + idade + zona + genero + atraso

m0 <- lm(update(f_media, saberpro ~ .), data = d)
m0y <- lm(f_media, data = d)
m1 <- beta_reg(f_media, ~ 1, d)

# [A2] Agrupamento: separar as 5 faculdades reunidas melhora o ajuste? (artigo: F = 1,38; p = 0,24)
m0_fac <- update(m0, . ~ . - area + faculdade)
anova(m0, m0_fac)
c(AIC_6 = AIC(m0), AIC_10 = AIC(m0_fac), BIC_6 = BIC(m0), BIC_10 = BIC(m0_fac))
juntas <- d$area == "Ciências Agrárias, Exatas e Engenharias"   # dispersão igual entre as 5?
r_j <- residuals(m0)[juntas]; f_j <- droplevels(d$faculdade[juntas])
anova(lm(abs(r_j - ave(r_j, f_j, FUN = median)) ~ f_j))         # Brown-Forsythe

# [C7] zona entra nos candidatos da precisão (estava no modelo da média, mas não aqui)
candidatos <- c("modalidade", "area", "estrato", "idade", "zona", "genero", "atraso")
# [C9] reformulate("1") no lugar de ~ 1 dentro de if/else (o RStudio marcava erro falso)
form_prec <- function(termos) reformulate(if (length(termos) == 0) "1" else termos)
m2_cheio <- beta_reg(f_media, form_prec(candidatos), d)
round(tabela_coef(m2_cheio)[-(1:m2_cheio$p), ], 4)
rv <- function(f0, f1) {
  est <- 2 * (f1$logLik - f0$logLik); gl <- f1$k - f0$k
  c(RV = est, gl = gl, p = pchisq(est, gl, lower.tail = FALSE))
}
# [C8] Este é o teste que vai para o artigo (pré-especificado). O teste M1 x M2 final,
# mais abaixo, vem depois da seleção feita nos mesmos dados e tem valor-p otimista.
teste_m1_cheio <- rv(m1, m2_cheio); teste_m1_cheio


termos <- candidatos
while (length(termos) > 0) {
  atual <- beta_reg(f_media, form_prec(termos), d)
  pv <- sapply(termos, function(t)
    rv(beta_reg(f_media, form_prec(setdiff(termos, t)), d), atual)[["p"]])
  names(pv) <- termos
  print(round(pv, 4))
  if (max(pv) < 0.05) break                     # todos significativos: para
  termos <- setdiff(termos, names(which.max(pv)))
}
f_prec <- form_prec(termos); f_prec
m2 <- beta_reg(f_media, f_prec, d)
m0h <- normal_het(f_media, f_prec, d)           # [A3] mesmo submodelo de dispersão de M2
c(m1 = m1$conv, m2 = m2$conv)
teste_m1_m2 <- if (m2$k > m1$k) rv(m1, m2) else NA; teste_m1_m2   # [C8] só informativo

summary(m0)
t0 <- cbind(est = coef(m0), confint(m0), p = summary(m0)$coef[, 4])
t2 <- tabela_coef(m2)
round(t2, 4)
# [A3] M0h: média em pontos e fator multiplicativo do desvio-padrão
t0h <- tabela_coef(m0h)
round(data.frame(est_pontos = 300 * t0h$est, ep_pontos = 300 * t0h$ep, p = t0h$p,
                 row.names = rownames(t0h))[1:m0h$p, ], 3)
round(cbind(t0h[-(1:m0h$p), c("est", "ep", "p")], fator_dp = exp(t0h$est[-(1:m0h$p)])), 4)

# Conferência com o pacote betareg (opcional)
if (requireNamespace("betareg", quietly = TRUE)) {
  f_br <- as.formula(paste(paste(deparse(f_media), collapse = ""), "|",
                           paste(deparse(f_prec[[2]]), collapse = "")))
  chk <- betareg::betareg(f_br, data = d)
  print(round(cbind(proprio = m2$coef, betareg = coef(chk)), 5))
  # [A9] erros-padrão e log-verossimilhança também (o betareg usa a informação esperada,
  # por isso os EPs podem diferir na 3ª ou 4ª casa decimal)
  print(round(cbind(ep_proprio = sqrt(diag(m2$vcov)), ep_betareg = sqrt(diag(vcov(chk)))), 5))
  print(c(logLik_proprio = m2$logLik, logLik_betareg = as.numeric(logLik(chk))))
}

####################Interpretação: razão de chances e efeito marginal médio (pontos)
b <- m2$coef[1:m2$p]

efeitos <- function(th) {
  fit <- m2; fit$coef <- th
  mu  <- as.vector(plogis(m2$X %*% th[1:m2$p]))
  dif <- function(var, nivel) {
    d1 <- d; d0 <- d
    d1[[var]] <- factor(nivel, levels = levels(d[[var]]))
    d0[[var]] <- factor(levels(d[[var]])[1], levels = levels(d[[var]]))
    300 * mean(predict_beta(fit, d1) - predict_beta(fit, d0))
  }
  # [C10] cada efeito recebe o nome do coeficiente correspondente (ex.: "modalidadeDistância")
  cat_ef <- function(var) {
    niv <- levels(d[[var]])[-1]
    setNames(sapply(niv, function(l) dif(var, l)), paste0(var, niv))
  }
  c(cat_ef("modalidade"), cat_ef("area"), cat_ef("estrato"),
    idade = 300 * th[["idade"]] * mean(mu * (1 - mu)),
    cat_ef("zona"), cat_ef("genero"),
    atraso = 300 * th[["atraso"]] * mean(mu * (1 - mu)))
}
emm_tab <- efeitos(m2$coef)
stopifnot(identical(names(emm_tab), names(b)[-1]))    # [C10] confere nomes e ordem, não só o tamanho

# [C11] IC 95% do EMM simulando 1.000 vetores da normal assintótica N(theta, J^-1)
set.seed(2026)                                        # [C12] semente própria
B <- 1000
sim <- MASS::mvrnorm(B, m2$coef, m2$vcov)
emm_boot <- apply(sim, 1, efeitos)
emm_ic <- t(apply(emm_boot, 1, quantile, c(.025, .975)))

stopifnot(identical(rownames(t0)[-1], names(b)[-1]))  # MQO e beta na mesma ordem
tab_media <- data.frame(
  MQO = t0[-1, "est"], MQO_li = t0[-1, 2], MQO_ls = t0[-1, 3],
  beta = b[-1], ep = sqrt(diag(m2$vcov))[2:m2$p], p = t2$p[2:m2$p],
  RC = exp(b[-1]), EMM = emm_tab, EMM_li = emm_ic[, 1], EMM_ls = emm_ic[, 2])
round(tab_media, 3)
write.csv(round(tab_media, 4), "tabelas/media.csv")

tab_prec <- t2[-(1:m2$p), ]; tab_prec$fator <- exp(tab_prec$est)
round(tab_prec, 4)
write.csv(round(tab_prec, 4), "tabelas/precisao.csv")

# Desvio-padrão previsto (pontos) vs. observado, por grupo
# [A6] dp_residuo (DP de saberpro - média ajustada) é a comparação justa com o previsto;
# o DP observado bruto inclui também a variação das médias dentro do grupo
dp_prev <- 300 * sqrt(m2$mu * (1 - m2$mu) / (1 + m2$phi))
dp_grupo <- function(v) data.frame(
  variavel = v, grupo = levels(d[[v]]),
  dp_previsto  = as.vector(tapply(dp_prev, d[[v]], mean)),
  dp_observado = as.vector(tapply(d$saberpro, d[[v]], sd)),
  dp_residuo   = as.vector(tapply(d$saberpro - 300 * m2$mu, d[[v]], sd)))
dp_tab <- rbind(dp_grupo("modalidade"), dp_grupo("area"), dp_grupo("genero"))
dp_tab[, 3:5] <- round(dp_tab[, 3:5], 2)
dp_tab
write.csv(dp_tab, "tabelas/dp_previsto.csv", row.names = FALSE)
# [A1] números citados no texto: faixas das médias e precisões ajustadas, e DP por
# modalidade x gênero na área de Educação (seção 3.3 do artigo)
range(300 * m2$mu); range(m2$phi)
edu <- d$area == "Ciências da Educação"
g_edu <- interaction(d$modalidade, d$genero, sep = " / ")[edu]
dp_edu <- data.frame(n = as.vector(table(g_edu)),
                     dp_previsto  = tapply(dp_prev[edu], g_edu, mean),
                     dp_observado = tapply(d$saberpro[edu], g_edu, sd),
                     dp_residuo   = tapply(d$saberpro[edu] - 300 * m2$mu[edu], g_edu, sd))
round(dp_edu, 1)



#################Diagnóstico
bp <- bptest(m0); bp
shapiro.test(rstandard(m0))
c(ajustados_fora = sum(fitted(m0y) <= 0 | fitted(m0y) >= 1),
  min = min(fitted(m0)), max = max(fitted(m0)))
rq2 <- res_quantil(m2)
shapiro.test(rq2)
# [A7] Qual cauda pesa mais: proporção de resíduos abaixo de -2 e acima de +2
# (na normal, 2,3% de cada lado) e assimetria. O envelope meio-normal não mostra isso.
assimetria <- function(x) mean((x - mean(x))^3) / sd(x)^3
caudas <- function(r) c(abaixo_de_menos2 = mean(r < -2), acima_de_2 = mean(r > 2),
                        assimetria = assimetria(r))
round(rbind(MQO = caudas(rstandard(m0)), M2 = caudas(rq2)), 3)

# [C13] Com n = 1.745 as bandas do envelope são muito estreitas no centro, e uma assimetria
# leve já deixa muitos pontos fora delas. A proporção fora é dada por região (centro e
# cauda), em vez de um número só, que exagerava o problema.
regiao_env <- function(q) cut(q, c(-Inf, 2, Inf), labels = c("centro", "cauda"))

# Envelope meio-normal simulado para o modelo beta
envelope <- function(fit, B = 100) {
  r <- sort(abs(res_quantil(fit)))
  sim <- replicate(B, {
    ds <- d
    ds$y <- rbeta(n, fit$mu * fit$phi, (1 - fit$mu) * fit$phi)
    ds$y <- pmin(pmax(ds$y, 1e-6), 1 - 1e-6)
    sort(abs(res_quantil(beta_reg(fit$f_media, fit$f_prec, ds))))
  })
  q <- qnorm((seq_along(r) + n - 1/8) / (2 * n + 1/2))
  lim <- apply(sim, 1, quantile, c(.025, .5, .975))
  list(q = q, r = r, lim = lim, fora = tapply(r < lim[1, ] | r > lim[3, ], regiao_env(q), mean))
}
set.seed(2026)                                        # [C12] semente própria
env2 <- envelope(m2); env2$fora

# Envelope meio-normal simulado para o MQO (mesma construção)
envelope_lm <- function(fit, B = 100) {
  r <- sort(abs(rstandard(fit)))
  sim <- replicate(B, {
    ds <- d
    ds$saberpro <- rnorm(n, fitted(fit), summary(fit)$sigma)
    sort(abs(rstandard(update(fit, data = ds))))
  })
  q <- qnorm((seq_along(r) + n - 1/8) / (2 * n + 1/2))
  lim <- apply(sim, 1, quantile, c(.025, .5, .975))
  list(q = q, r = r, lim = lim, fora = tapply(r < lim[1, ] | r > lim[3, ], regiao_env(q), mean))
}
set.seed(2026)                                        # [C12] semente própria
env0 <- envelope_lm(m0); env0$fora

# Influência: coeficientes com e sem as 10 observações de maior |resíduo|
top <- order(abs(rq2), decreasing = TRUE)[1:10]
m2_sem <- beta_reg(f_media, f_prec, d[-top, ])
# [A8] ... e sem as 10 de maior distância de Cook, que pega também alavancagem
# (atraso ou idade extremos). Aproximação de um passo: D_i = s_i' J^{-1} s_i / k.
S2 <- escore_obs(m2)
cook2 <- rowSums((S2 %*% m2$vcov) * S2) / m2$k
top_c <- order(cook2, decreasing = TRUE)[1:10]
d[top_c, c("saberpro", "modalidade", "area", "idade", "atraso", "genero")]
m2_semc <- beta_reg(f_media, f_prec, d[-top_c, ])
round(cbind(completo = m2$coef, sem_top10 = m2_sem$coef, sem_top10_cook = m2_semc$coef), 3)
summary(cooks.distance(m0))

# Figura de diagnóstico: os mesmos 3 gráficos para cada modelo
# [C14] figura completada (a versão anterior parava em "painel_esc" e não desenhava nada)
painel_res <- function(x, r, xlab, ylab, titulo) {
  plot(x, r, pch = 20, cex = .5, col = "grey40", xlab = xlab, ylab = ylab, main = titulo)
  abline(h = c(-2, 0, 2), lty = c(3, 2, 3))
}
painel_esc <- function(x, r, xlab, ylab, titulo) {
  plot(x, abs(r), pch = 20, cex = .5, col = "grey40", xlab = xlab, ylab = ylab, main = titulo)
  lines(lowess(x, abs(r)), lwd = 2, col = "#E69F00")
}
painel_env <- function(env, ylab, titulo) {
  plot(env$q, env$r, pch = 20, cex = .5, ylim = range(env$r, env$lim),
       xlab = "Quantis meio-normais", ylab = ylab, main = titulo)
  lines(env$q, env$lim[1, ]); lines(env$q, env$lim[3, ]); lines(env$q, env$lim[2, ], lty = 2)
}
pdf("figures/diagnostico.pdf", width = 11, height = 7.5)
par(mfrow = c(2, 3), mar = c(4.5, 4.5, 2, 1))
painel_res(fitted(m0), rstandard(m0), "Valores ajustados (pontos)", "Resíduo padronizado", "(a) MQO: resíduos")
painel_esc(fitted(m0), rstandard(m0), "Valores ajustados (pontos)", "|Resíduo padronizado|", "(b) MQO: escala")
painel_env(env0, "|Resíduo padronizado|", "(c) MQO: envelope")
painel_res(300 * m2$mu, rq2, "Média ajustada (pontos)", "Resíduo quantílico", "(d) Beta M2: resíduos")
painel_esc(300 * m2$mu, rq2, "Média ajustada (pontos)", "|Resíduo quantílico|", "(e) Beta M2: escala")
painel_env(env2, "|Resíduo quantílico|", "(f) Beta M2: envelope")
dev.off()


#######################Comparação: AIC, BIC, pseudo-R2 e REQM em validação cruzada (10 partições)

aic <- function(ll, k) -2 * ll + 2 * k
bic <- function(ll, k) -2 * ll + log(n) * k
k0 <- length(coef(m0y)) + 1                             # coeficientes + sigma
comp <- data.frame(
  modelo = c("M0 MQO", "M1 Beta phi constante", "M2 Beta phi variavel", "M0h Normal sigma variavel"),
  k      = c(k0, m1$k, m2$k, m0h$k),                                          # [A3] M0h
  logLik = c(as.numeric(logLik(m0y)), m1$logLik, m2$logLik, m0h$logLik),
  R2     = c(summary(m0)$r.squared, m1$pseudoR2, m2$pseudoR2, NA),
  # [A5] R2 na mesma escala para todos (o pseudo-R2 da beta é na escala logit)
  R2_y   = c(cor(d$y, fitted(m0y))^2, cor(d$y, m1$mu)^2, cor(d$y, m2$mu)^2, cor(d$y, m0h$mu)^2))
comp$AIC <- aic(comp$logLik, comp$k); comp$BIC <- bic(comp$logLik, comp$k)

set.seed(2026)                                          # [C12] semente própria
folds <- sample(rep(1:10, length.out = n))
cv <- sapply(1:4, function(j) {
  pred <- numeric(n); ll <- 0
  for (k in 1:10) {
    tr <- d[folds != k, ]; te <- d[folds == k, ]
    if (j == 1) {
      f <- lm(f_media, tr); pred[folds == k] <- predict(f, te)
      ll <- ll + sum(dnorm(te$y, pred[folds == k], summary(f)$sigma, log = TRUE))
    } else if (j == 4) {                                # [A3] M0h
      f <- normal_het(f_media, f_prec, tr)
      pred[folds == k] <- model.matrix(delete.response(terms(f_media)), te) %*% f$coef[1:f$p]
      s <- exp(model.matrix(f_prec, te) %*% f$coef[f$p + 1:f$q])
      ll <- ll + sum(dnorm(te$y, pred[folds == k], s, log = TRUE))
    } else {
      f <- beta_reg(f_media, if (j == 2) reformulate("1") else f_prec, tr)   # [C9]
      mu <- predict_beta(f, te)
      Zt <- model.matrix(f$f_prec, te); phi <- exp(Zt %*% f$coef[f$p + 1:f$q])
      pred[folds == k] <- mu
      ll <- ll + sum(dbeta(te$y, mu * phi, (1 - mu) * phi, log = TRUE))
    }
  }
  c(REQM = sqrt(mean((300 * (d$y - pred))^2)), logLik_pred = ll)
})
comp$REQM_VC <- cv["REQM", ]; comp$logLik_pred_VC <- cv["logLik_pred", ]
comp
write.csv(cbind(comp[1:2], round(comp[-(1:2)], 3)), "tabelas/comparacao.csv", row.names = FALSE)

# Intervalos de predição de 95%: cobertura empírica (MQO, M0h e M2)
li0 <- predict(m0, newdata = d, interval = "prediction")    # [C15] newdata: sem o aviso
q_lo <- 300 * qbeta(.025, m2$mu * m2$phi, (1 - m2$mu) * m2$phi)
q_hi <- 300 * qbeta(.975, m2$mu * m2$phi, (1 - m2$mu) * m2$phi)
h_lo <- 300 * (m0h$mu - qnorm(.975) * m0h$sigma)            # [A3] M0h
h_hi <- 300 * (m0h$mu + qnorm(.975) * m0h$sigma)
dentro  <- cbind(MQO = d$saberpro >= li0[, "lwr"] & d$saberpro <= li0[, "upr"],
                 M0h = d$saberpro >= h_lo & d$saberpro <= h_hi,
                 Beta = d$saberpro >= q_lo & d$saberpro <= q_hi)
largura <- cbind(MQO = li0[, "upr"] - li0[, "lwr"], M0h = h_hi - h_lo, Beta = q_hi - q_lo)
# [A4] cobertura e largura média também por gênero e por modalidade x gênero: é onde a
# dispersão difere, e onde um intervalo de largura constante deve errar
resumo_int <- function(g) {
  g <- factor(g)
  out <- data.frame(grupo = levels(g), n = as.vector(table(g)))
  for (m in colnames(dentro)) out[[paste0("cob_", m)]] <- as.vector(tapply(dentro[, m], g, mean))
  for (m in colnames(largura)) out[[paste0("larg_", m)]] <- as.vector(tapply(largura[, m], g, mean))
  out
}
cobertura <- rbind(resumo_int(rep("Total", n)), resumo_int(d$modalidade), resumo_int(d$genero),
                   resumo_int(interaction(d$modalidade, d$genero, sep = " / ")))
cobertura[, -(1:2)] <- round(cobertura[, -(1:2)], 3); cobertura
write.csv(cobertura, "tabelas/cobertura.csv", row.names = FALSE)

# Médias ajustadas por perfil (figura de interpretação)
perfil <- expand.grid(modalidade = levels(d$modalidade), area = "Ciências da Educação",
                      estrato = levels(d$estrato), idade = median(d$idade),
                      zona = "Urbana", genero = "Feminino", atraso = 0:8)
perfil$zona   <- factor(perfil$zona,   levels(d$zona))
perfil$genero <- factor(perfil$genero, levels(d$genero))
perfil$area   <- factor(perfil$area,   levels(d$area))
stopifnot(!anyNA(perfil$area))
perfil$mu <- 300 * predict_beta(m2, perfil)

pdf("figures/efeitos.pdf", width = 6, height = 4.2)
par(mar = c(4.5, 4.5, 1, 1))
cores <- c("#0072B2", "#E69F00", "#009E73")
tipos <- c(1, 2)
plot(NA, xlim = c(0, 8), ylim = range(perfil$mu) + c(0, 10), xlab = "Semestres de atraso",
     ylab = "Média ajustada (pontos)")
for (m in seq_along(levels(d$modalidade))) for (e in seq_along(levels(d$estrato))) {
  s <- perfil[perfil$modalidade == levels(d$modalidade)[m] & perfil$estrato == levels(d$estrato)[e], ]
  lines(s$atraso, s$mu, col = cores[e], lty = tipos[m], lwd = 2.5)
}
legend("top", bty = "n", cex = .8, ncol = 2,
       legend = c(paste("Estrato", levels(d$estrato)), levels(d$modalidade)),
       col = c(cores, "grey30", "grey30"), lty = c(1, 1, 1, tipos), lwd = 2.5)
dev.off()

#######################[A10] Sensibilidade das suposições
# Independência: estudantes do mesmo programa no mesmo centro (CAT) compartilham professores,
# tutores e contexto. Modelo linear com intercepto aleatório por programa x CAT (nlme vem
# com o R). Se a correlação intraclasse (CCI) for relevante, os EPs da Tabela 3 estão pequenos.
length(unique(d$programa_cat))
m0_misto <- nlme::lme(formula(m0), random = ~ 1 | programa_cat, data = d, method = "REML")
vc <- as.numeric(nlme::VarCorr(m0_misto)[, "Variance"])
c(var_grupo = vc[1], var_residuo = vc[2], CCI = vc[1] / sum(vc))
sens_misto <- cbind(MQO = coef(m0), EP_MQO = sqrt(diag(vcov(m0))),
                    misto = nlme::fixef(m0_misto), EP_misto = sqrt(diag(vcov(m0_misto))))
round(sens_misto, 3)
# Linearidade de idade e atraso: splines naturais + teste RV (nós do atraso fixos porque
# muitos valores são 0)
f_nl <- update(f_media, . ~ . - idade - atraso + ns(idade, df = 3) +
                 ns(atraso, knots = c(1, 3), Boundary.knots = range(d$atraso)))
m2_nl <- beta_reg(f_nl, f_prec, d)
teste_linear <- rv(m2, m2_nl); teste_linear

save(d, m0, m0y, m0h, m1, m2, comp, tab_media, tab_prec, dp_tab, dp_edu, teste_m1_cheio,
     teste_m1_m2, bp, env0, env2, cobertura, sens_misto, teste_linear, tab_cursos,
     file = "resultados.RData")
sessionInfo()
