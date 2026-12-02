#Luiz Fernando Silva Correia
# 04261130


# ---------- 1. Empilhar os três lotes ----------
arquivos <- list.files(pattern = "^gta_data_batch.*\\.csv$")
df <- do.call(rbind, lapply(arquivos, read.csv, stringsAsFactors = FALSE))
df$X <- NULL                      # coluna de índice sem nome
dim(df)                           # esperado: 567 linhas

# ---------- 2. Ler e juntar o custo de upgrade ----------
arq_custo <- list.files(pattern = "^gta_data_upgrade_cost.*\\.csv$")
custo <- do.call(rbind, lapply(arq_custo, read.csv, stringsAsFactors = FALSE))
custo$X <- NULL

# remove duplicatas do custo antes do merge (evita multiplicar linhas)
custo <- custo[!duplicated(custo$vehicle_url), ]

# all.x = TRUE: mantém todos os veículos dos lotes, mesmo sem custo
df <- merge(df, custo, by = "vehicle_url", all.x = TRUE)
dim(df)                           # 567 linhas, +1 coluna (upgrade_cost)

# ---------- 3. Duplicados ----------
sum(duplicated(df$vehicle_url))   # quantos veículos repetidos
df <- df[!duplicated(df$vehicle_url), ]   # mantém a primeira ocorrência

# ---------- 4. Conversão para numérico ----------
# Remove tudo que não é dígito (serve para preço, peso e custo de upgrade)
so_digitos <- function(x) as.numeric(gsub("[^0-9]", "", x))

# Remove tudo que não é dígito ou ponto (serve para as notas, ex.: "Speed\n76.07")
so_numero <- function(x) as.numeric(gsub("[^0-9.]", "", x))

df$price          <- so_digitos(df$price)          # "$3,724,000"  -> 3724000
df$weight_in_kg   <- so_digitos(df$weight_in_kg)   # "40,000\tKG"  -> 40000
df$upgrade_cost   <- so_digitos(df$upgrade_cost)   # "...\n$609,750\n" -> 609750

# Velocidade real: pega só o número antes de "km/h"
df$top_speed_real <- as.numeric(sub(".*\\(([0-9.]+) km/h\\).*", "\\1", df$top_speed_real))

# Tempo de volta "m:ss.mmm" -> segundos
partes <- strsplit(df$lap_time, ":")
df$lap_time <- sapply(partes, function(p) {
  if (length(p) != 2) return(NA_real_)
  as.numeric(p[1]) * 60 + as.numeric(p[2])
})

# Cinco notas de desempenho
notas <- c("speed", "acceleration", "braking", "handling", "overall")
df[notas] <- lapply(df[notas], so_numero)

# (opcional) resistências a armas, caso queira usá-las depois
res <- paste0("weapon", 1:5, "_resistance")
df[res] <- lapply(df[res], as.numeric)

# ---------- 5. Valores ausentes e summary ----------
colSums(is.na(df))                # NAs por variável

vars_num <- c("price", "top_speed_real", "lap_time", "weight_in_kg",
              notas, "upgrade_cost")
summary(df[vars_num])

# ---------- PARTE 2: Correlação ----------
library(corrplot)

dados <- df[vars_num]
mat_cor <- cor(dados, use = "pairwise.complete.obs", method = "pearson")
round(mat_cor, 2)

# matriz de p-valores
n <- ncol(dados)
mat_p <- matrix(NA, n, n, dimnames = list(names(dados), names(dados)))
for (i in 1:n) for (j in 1:n) {
  if (i != j) mat_p[i, j] <- cor.test(dados[[i]], dados[[j]])$p.value
  else mat_p[i, j] <- 0
}
round(mat_p, 4)

corrplot(mat_cor, method = "color", type = "upper",
         addCoef.col = "black", number.cex = 0.6,
         p.mat = mat_p, sig.level = 0.05, insig = "blank",
         tl.col = "black", tl.srt = 45)

# ---------- PARTE 3: Regressão ----------
hist(df$price, breaks = 30, col = "steelblue",
     main = "Distribuição do preço", xlab = "Preço (US$)")
# Esperado: assimétrica à direita (cauda longa de carros caros)

modelo <- lm(price ~ top_speed_real + acceleration + braking +
               handling + weight_in_kg, data = df)
summary(modelo)

# coeficientes padronizados
df_pad <- as.data.frame(scale(df[c("price", "top_speed_real", "acceleration",
                                   "braking", "handling", "weight_in_kg")]))
modelo_pad <- lm(price ~ ., data = df_pad)
coef(modelo_pad)



# Atividade Avaliativa 03 - ACO3

# variavel categorica: manufacturer
# variavel numérica: speed

# acredito que a variavel speed mude entre os grupos de fabricantes de carro, por conta que nem toda fabricante produz o mesmo tipo de carro ou veiculo.

# 5 fabricantes com mais veículos
top5 <- names(sort(table(df$manufacturer), decreasing = TRUE))[1:5]

# data frame simples: fabricante + velocidade
dados <- data.frame(
  fabricante = factor(df$manufacturer[df$manufacturer %in% top5]),
  velocidade = df$speed[df$manufacturer %in% top5]
)

# remove linhas sem velocidade
dados <- na.omit(dados)

head(dados)
table(dados$fabricante)

# Análise exploratória


#Sim as medias são semelhantes, elas estão concentradas entre 70 a 80, ainda sim aparecem outliners nos fabricantes (Bravado, Pegassi, Vapid)

# remove veículos sem velocidade
base <- df[!is.na(df$speed), ]

# 5 fabricantes com mais veículos
top5 <- names(sort(table(base$manufacturer), decreasing = TRUE))[1:5]


# todos os veículos dessas 5 fabricantes
dados <- data.frame(
  fabricante = factor(base$manufacturer[base$manufacturer %in% top5]),
  velocidade = base$speed[base$manufacturer %in% top5]
)

table(dados$fabricante)   # n diferente em cada grupo


boxplot(velocidade ~ fabricante, data = dados,
        col = "steelblue",
        main = "Velocidade por fabricante",
        xlab = "Fabricante", ylab = "Velocidade")



#. Hipóteses
# H0: a velocidade média é a mesma nas 5 fabricantes.
# H1: pelo menos uma fabricante tem velocidade média diferente das outras.


#Anova de um fator

modelo <- aov(velocidade ~ fabricante, data = dados)
summary(modelo)


tk <- as.data.frame(TukeyHSD(modelo)$fabricante)

tk[tk$`p adj` < 0.05, ]    # pares com médias diferentes
tk[tk$`p adj` >= 0.05, ]   # pares sem diferença



#A ANOVA indicou diferença entre as velocidades médias das fabricantes (F(4, 160) = 2,504; p = 0,0444), rejeitando H0 a 5%. Porém, o teste de Tukey
#não identificou nenhum par de fabricantes com diferença significativa (todos com p ajustado > 0,05; o menor foi Vapid-Pegassi, p = 0,097).
#Assim, a evidência de diferença é fraca e o efeito do fabricante sobre a velocidade é pequeno (cerca de 6% da variação), o que combina com o boxplot, em que as médias ficam entre 70 e 80 com muita sobreposição.

# -- SOBRE O VALOR F --

# 1. Numerador (152,84): mede o quanto a média de velocidade muda de uma
#    fabricante para outra.
#    Denominador (61,04): mede o quanto os carros da mesma fabricante são
#    diferentes entre si.

# 2. 152,84 / 61,04 = 2,504, que é o F da tabela.
#~152.84 / 61.04

# 3. Perto de 1. Se a fabricante não importasse, a diferença entre fabricantes
#    seria igual à diferença normal entre carros, e a divisão daria 1.

# 4. O F é baixo. As fabricantes são parecidas entre si, e a diferença de um
#    carro para outro dentro da mesma fabricante é quase do mesmo tamanho que
#    a diferença entre fabricantes.


# -- SOBRE O VALOR P --

# 5. Se H0 fosse verdadeira, a probabilidade de obter um F igual ou maior que
#    2,504 seria de 4,4%.

# 6. Como 0,0444 é menor que 0,05, rejeitamos H0.
#    Em palavras simples: se todas as marcas fossem iguais em velocidade, seria
#    raro ver essa diferença nos dados. Então parece que alguma marca é um pouco
#    diferente. Mas a diferença é pequena, e o Tukey não achou qual marca é.
#    No GTA, a marca quase não diz se o carro é rápido.

# 7. Verdadeiro ou falso:
#    1) Falso. O p não diz se H0 é verdadeira. Ele diz o quão raro é o
#       resultado, supondo que H0 é verdadeira.
#    2) Falso. A ANOVA só mostra que pelo menos uma marca é diferente, não todas.
#    3) Falso. O p diz se a diferença provavelmente não é coincidência, não se
#       ela é grande. No nosso caso a diferença é pequena (a marca explica só
#       6% da velocidade).


