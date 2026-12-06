# Analisis LRPD 03: mortalidad en pacientes con COVID-19 y diabetes
# Ejecutar desde la carpeta principal del repositorio.

archivo_datos <- file.path("datos", "s12_hipert_covid.csv")
if (!file.exists(archivo_datos)) {
  stop("No se encontro datos/s12_hipert_covid.csv. Coloca alli la base de datos.")
}

datos <- read.csv(archivo_datos, stringsAsFactors = FALSE, na.strings = c("", "NA"))
variables <- c("desenlace", "edad", "sexo", "hipert", "p_a_sistolica",
               "p_a_diastolica", "frec_cardiaca", "frec_respiratoria")
faltantes <- setdiff(variables, names(datos))
if (length(faltantes) > 0) {
  stop("Faltan columnas requeridas: ", paste(faltantes, collapse = ", "))
}

# El segundo nivel de desenlace define el evento modelado: fallecido.
datos$desenlace <- factor(tolower(trimws(datos$desenlace)),
                           levels = c("vivo", "fallecido"))
datos$sexo <- factor(tolower(trimws(datos$sexo)),
                     levels = c("femenino", "masculino"))
datos$hipert <- factor(tolower(trimws(datos$hipert)),
                       levels = c("no", "si"))

# Excluye registros incompletos en las variables del modelo.
datos_modelo <- datos[complete.cases(datos[, variables]), variables]
if (nlevels(droplevels(datos_modelo$desenlace)) != 2) {
  stop("El desenlace debe incluir las categorias vivo y fallecido.")
}

modelo <- glm(
  desenlace ~ edad + sexo + hipert + p_a_sistolica + p_a_diastolica +
    frec_cardiaca + frec_respiratoria,
  data = datos_modelo,
  family = binomial(link = "logit")
)

# Resume los coeficientes como odds ratios e intervalos de confianza del 95%.
coeficientes <- coef(summary(modelo))
resultados <- data.frame(
  variable = rownames(coeficientes),
  OR = exp(coeficientes[, 1]),
  IC95_inferior = exp(coeficientes[, 1] - 1.96 * coeficientes[, 2]),
  IC95_superior = exp(coeficientes[, 1] + 1.96 * coeficientes[, 2]),
  p_valor = coeficientes[, 4],
  row.names = NULL
)

cat("Registros incluidos:", nrow(datos_modelo), "de", nrow(datos), "\n")
print(resultados)
dir.create("resultados", showWarnings = FALSE)
write.csv(resultados, file.path("resultados", "odds_ratios.csv"), row.names = FALSE)
