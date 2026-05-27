library(plumber)
library(rpart)

dados <- read.csv(
  "C:/Users/mgpes/Downloads/oryx_Reduced.csv"
)

dados <- dados[, c(
  "WMC",
  "McCC",
  "CBO",
  "LCOM5",
  "DIT",
  "dev_commits",
  "prev_fixes"
)]

dados <- na.omit(dados)

modelo <- rpart(
  WMC ~ McCC + CBO + LCOM5 + DIT + dev_commits + prev_fixes,
  data = dados,
  method = "anova"
)

#* @get /
function() {
  "API funcionando"
}

#* @get /prever
function(mccc, cbo, lcom5, dit, commits, fixes) {
  
  entrada <- data.frame(
    McCC = as.numeric(mccc),
    CBO = as.numeric(cbo),
    LCOM5 = as.numeric(lcom5),
    DIT = as.numeric(dit),
    dev_commits = as.numeric(commits),
    prev_fixes = as.numeric(fixes)
  )
  
  resultado <- predict(modelo, entrada)
  
  list(
    WMC_previsto = round(resultado, 2)
  )
}