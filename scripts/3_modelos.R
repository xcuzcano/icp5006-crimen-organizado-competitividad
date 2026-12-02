# Script 3: modelos de regresión
#
# Modelos para las secciones "Construcción de los modelos" y "Resultados"
# Usa la base del script 1 (data/procesados/base_analisis.csv)
#
# Paquetes nuevos (x si no están):
# install.packages(c("sandwich", "lmtest", "marginaleffects", "flextable",
#                    "officer", "spdep", "spatialreg"))
#
# Guarda las tablas en la carpeta tablas/ (también un Word con las tablas listas)
# y la figura 4 y 5 en figuras/

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(sandwich)
library(lmtest)
library(marginaleffects)
library(flextable)
library(officer)
library(spdep)
library(spatialreg)

dir.create("tablas", showWarnings = FALSE)
dir.create("figuras", showWarnings = FALSE)

#estado y año como factores para que entren como efectos fijos
base <- read_csv("data/procesados/base_analisis.csv", show_col_types = FALSE) |>
  mutate(estado = factor(estado),
         anio = factor(anio),
         veb_campanas_log = log1p(veb_campanas),
         veb_todos_log = log1p(veb_todos))

#cada municipio aparece hasta 3 veces (2018, 2021, 2024)entonces sus
#observaciones no son independientes, por tanto, agrupamos los errores por municipio
ee_cluster <- function(m) vcovCL(m, cluster = ~ cvegeo)

# 1. Modelos principales
# M1 solo la violencia, M2 agrega controles, M3 agrega VeB, M4 agrega vecinos (H2)

m1 <- lm(nec ~ ucdp_log, data = base)
m2 <- lm(nec ~ ucdp_log + log_lista_nominal + estado + anio, data = base)
m3 <- lm(nec ~ ucdp_log + veb_log + log_lista_nominal + estado + anio, data = base)
m4 <- lm(nec ~ ucdp_log + veb_log + ucdp_vecinos_log + log_lista_nominal + estado + anio, data = base)

#para mirar rápido los coeficientes con errores agrupados
coeftest(m4, vcov. = ee_cluster(m4))[2:5, ]

# 2. Modelo espacial (siguiendo el Lab 11)
# Matriz de vecinos con criterio queen (los vecinos se calcularon en el script 1)
# Como la base junta tres elecciones, cada municipio solo se conecta con sus
# vecinos que votaron en la misma elección
 
vecinos_df <- read_csv("data/procesados/vecinos_municipios.csv", show_col_types = FALSE)
llave <- paste(base$anio, base$cve_ent, base$cve_mun)
 
pares <- base |>
  transmute(fila = row_number(), anio, cve_ent, cve_mun) |>
  inner_join(vecinos_df, by = c("cve_ent", "cve_mun"), relationship = "many-to-many") |>
  mutate(fila_vecino = match(paste(anio, vecino_ent, vecino_mun), llave)) |>
  filter(!is.na(fila_vecino))
 
#lo dejamos como objeto "nb" de spdep, una lista con los vecinos de cada fila
nb_queen <- split(pares$fila_vecino, factor(pares$fila, levels = seq_len(nrow(base))))
nb_queen <- lapply(nb_queen, function(x) if (length(x) == 0) 0L else sort(as.integer(x)))
names(nb_queen) <- NULL
class(nb_queen) <- "nb"
attr(nb_queen, "region.id") <- llave
summary(nb_queen)   #algunos municipios no tienen vecinos que votaran ese año
 
#matriz estandarizada por filas, como en el lab que mandó la profe
#zero.policy = TRUE deja pasar a los municipios sin vecinos
nb_queen_lw <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)
 
#el NEC se parece entre municipios vecinos? (I de Moran)
moran_nec <- moran.test(base$nec, listw = nb_queen_lw, zero.policy = TRUE)
moran_nec
 
#queda dependencia espacial en lo que el M4 no explica? (residuos)
moran_m4 <- lm.morantest(m4, listw = nb_queen_lw, zero.policy = TRUE)
moran_m4

#pruebas de multiplicadores de Lagrange para elegir entre rezago y error espacial
#(en versiones nuevas de spdep esta función se llama lm.RStests y los nombres
#cambian a RSerr, RSlag, adjRSerr, adjRSlag... el orden es el mismo)
lm_tests <- lm.LMtests(m4, listw = nb_queen_lw, test = "all", zero.policy = TRUE)
lm_tests
 
#los dos modelos del lab, con la misma fórmula que el M4
#method = "Matrix" porque son 5321 observaciones (con el método por defecto es muy lento)
#trs son las trazas de la matriz de vecinos... con ellas los errores estándar del
#modelo de rezago salen exactos (sin ellas cambian según la versión del paquete)
#puede salir un aviso del paquete Matrix sobre "sqrt", no afecta
trazas <- trW(as(nb_queen_lw, "CsparseMatrix"), type = "mult")
m_lag <- lagsarlm(formula(m4), data = base, listw = nb_queen_lw,
                  zero.policy = TRUE, method = "Matrix", trs = trazas)
m_error <- errorsarlm(formula(m4), data = base, listw = nb_queen_lw,
                      zero.policy = TRUE, method = "Matrix")
 
summary(m_lag)$Coef[2:5, ]
summary(m_error)$Coef[2:5, ]
 
#después del modelo espacial, sigue la dependencia en los residuos?
moran_lag <- moran.test(residuals(m_lag), nb_queen_lw, zero.policy = TRUE)
moran_error <- moran.test(residuals(m_error), nb_queen_lw, zero.policy = TRUE)
 
#en el modelo de rezago el coeficiente no es el efecto completo, se separa en
#efecto directo (en el municipio) e indirecto (lo que se transmite a los vecinos)
impactos_lag <- impacts(m_lag, tr = trazas)
impactos_lag$direct[1:4]
impactos_lag$indirect[1:4]
 
#resumen de las pruebas espaciales, para el texto
pruebas_espaciales <- tibble(
  prueba = c("I de Moran del NEC", "I de Moran de los residuos (M4)",
             "LM error", "LM rezago", "LM error robusto", "LM rezago robusto",
             "I de Moran de los residuos (rezago espacial)", "I de Moran de los residuos (error espacial)"),
  valor = c(moran_nec$estimate[1], moran_m4$estimate[1],
            sapply(lm_tests[1:4], function(t) t$statistic),
            moran_lag$estimate[1], moran_error$estimate[1]),
  p = c(moran_nec$p.value, moran_m4$p.value,
        sapply(lm_tests[1:4], function(t) t$p.value),
        moran_lag$p.value, moran_error$p.value))
write_csv(mutate(pruebas_espaciales, across(where(is.numeric), ~ signif(.x, 4))),
          "tablas/pruebas_espaciales.csv")
pruebas_espaciales


# 3. Robustez (mismos controles que M4)
# r1: violencia como 0/1 en vez de cantidad
# r2: VeB solo área "Elecciones y campañas" (candidaturas y equipos de campaña)
# r3: VeB incluyendo a policías
# r4: Poisson con el número de candidaturas (sugerencia de la profe)
# y el M4 por separado para cada año

r1 <- lm(nec ~ ucdp_hubo + veb_hubo + ucdp_vecinos_log + log_lista_nominal + estado + anio, data = base)
r2 <- lm(nec ~ ucdp_log + veb_campanas_log + ucdp_vecinos_log + log_lista_nominal + estado + anio, data = base)
r3 <- lm(nec ~ ucdp_log + veb_todos_log + ucdp_vecinos_log + log_lista_nominal + estado + anio, data = base)
r4 <- glm(n_candidaturas ~ ucdp_log + veb_log + ucdp_vecinos_log + log_lista_nominal + estado + anio,
          family = poisson, data = base)
		  
#en Poisson la varianza debería ser parecida a la media, si es menor a 1 hay
#subdispersión (los errores agrupados igual corrigen la incertidumbre)
sum(residuals(r4, type = "pearson")^2) / r4$df.residual

#en un solo año no va el efecto fijo de año
m_2018 <- lm(nec ~ ucdp_log + veb_log + ucdp_vecinos_log + log_lista_nominal + estado,
             data = filter(base, anio == "2018"))
m_2021 <- lm(nec ~ ucdp_log + veb_log + ucdp_vecinos_log + log_lista_nominal + estado,
             data = filter(base, anio == "2021"))
m_2024 <- lm(nec ~ ucdp_log + veb_log + ucdp_vecinos_log + log_lista_nominal + estado,
             data = filter(base, anio == "2024"))


# 4. Tablas de resultados
# coeficiente con estrellas y en la fila de abajo, el error
# estándar entre paréntesis. Título arriba y notas abajo.
 
#nombre de cada fila: las variables que miden lo mismo van en la misma fila
#(en la nota de cada tabla se aclara cómo se midió en cada modelo)
nombres <- c(ucdp_log          = "Violencia del crimen organizado",
             ucdp_hubo         = "Violencia del crimen organizado",
             veb_log           = "Violencia político-criminal",
             veb_campanas_log  = "Violencia político-criminal",
             veb_todos_log     = "Violencia político-criminal",
             veb_hubo          = "Violencia político-criminal",
             ucdp_vecinos_log  = "Violencia en municipios vecinos",
             log_lista_nominal = "Tamaño (log lista nominal)",
             "(Intercept)"     = "Constante")
 
dec <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",")
miles <- function(x) format(x, big.mark = ".", decimal.mark = ",")
 
estrellas <- function(p) {
  p <- as.numeric(p)   #en algunas versiones de spatialreg el valor p viene como matriz
  case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", p < 0.1 ~ "+", TRUE ~ "")
}
 
#coeficientes de cada modelo, con errores agrupados si es MCO o Poisson
#y con los errores del propio modelo si es espacial
coeficientes <- function(m) {
  if (inherits(m, "Sarlm")) {
    ct <- summary(m)$Coef
  } else {
    ct <- coeftest(m, vcov. = ee_cluster(m))
  }
  vars <- intersect(names(nombres), rownames(ct))
  tibble(variable = unname(nombres[vars]), est = ct[vars, 1], ee = ct[vars, 2], p = ct[vars, 4])
}
 
#se arma la tabla, dos filas por variable y al final las filas de ajuste
armar_tabla <- function(modelos, filas_extra) {
  orden <- unique(unname(nombres))
  coefs <- bind_rows(lapply(modelos, coeficientes), .id = "modelo") |>
    mutate(variable = factor(variable, levels = orden),
           coef = paste0(dec(est), estrellas(p)),
           ee = paste0("(", dec(ee), ")"))
  arriba <- coefs |> select(variable, modelo, coef) |> pivot_wider(names_from = modelo, values_from = coef)
  abajo <- coefs |> select(variable, modelo, ee) |> pivot_wider(names_from = modelo, values_from = ee)
  cuerpo <- bind_rows(mutate(arriba, fila = 1), mutate(abajo, fila = 2)) |>
    arrange(variable, fila) |>
    mutate(variable = ifelse(fila == 1, as.character(variable), "")) |>
    select(Variable = variable, all_of(names(modelos)))
  extra <- as_tibble(setNames(filas_extra, c("Variable", names(modelos))))
  mutate(bind_rows(cuerpo, extra), across(everything(), ~ replace_na(.x, "")))
}
 
r2_aj <- function(m) dec(max(summary(m)$adj.r.squared, 0), 2)   #en M1 sale levemente negativo
n_obs <- function(m) miles(nobs(m))
aic <- function(m) miles(round(AIC(m)))
 
#tabla 5: modelos principales
tabla_modelos <- armar_tabla(
  list("(1)" = m1, "(2)" = m2, "(3)" = m3, "(4)" = m4),
  list(c("Efectos fijos de estado", "Efectos fijos de año", "Observaciones", "R² ajustado"),
       c("No", "No", n_obs(m1), r2_aj(m1)),
       c("Sí", "Sí", n_obs(m2), r2_aj(m2)),
       c("Sí", "Sí", n_obs(m3), r2_aj(m3)),
       c("Sí", "Sí", n_obs(m4), r2_aj(m4))))
 
#tabla 6: modelo espacial
tabla_espacial <- armar_tabla(
  list("(1)" = m4, "(2)" = m_lag, "(3)" = m_error),
  list(c("ρ (rezago espacial del NEC)", "λ (error espacial)", "I de Moran de los residuos",
         "Efectos fijos de estado y año", "Observaciones", "AIC"),
       c("", "", paste0(dec(moran_m4$estimate[1]), estrellas(moran_m4$p.value)), "Sí", n_obs(m4), aic(m4)),
       c(paste0(dec(m_lag$rho), estrellas(summary(m_lag)$LR1$p.value)), "",
         paste0(dec(moran_lag$estimate[1]), estrellas(moran_lag$p.value)), "Sí", n_obs(m4), aic(m_lag)),
       c("", paste0(dec(m_error$lambda), estrellas(summary(m_error)$LR1$p.value)),
         paste0(dec(moran_error$estimate[1]), estrellas(moran_error$p.value)), "Sí", n_obs(m4), aic(m_error))))
 
#Tabla 7: robustez con otras mediciones
tabla_robustez <- armar_tabla(
  list("(1)" = r1, "(2)" = r2, "(3)" = r3, "(4)" = r4),
  list(c("Efectos fijos de estado y año", "Observaciones", "R² ajustado", "AIC"),
       c("Sí", n_obs(r1), r2_aj(r1), ""),
       c("Sí", n_obs(r2), r2_aj(r2), ""),
       c("Sí", n_obs(r3), r2_aj(r3), ""),
       c("Sí", n_obs(r4), "", aic(r4))))
 
#Tabla 8: un modelo por elección
tabla_anios <- armar_tabla(
  list("(1)" = m_2018, "(2)" = m_2021, "(3)" = m_2024),
  list(c("Efectos fijos de estado", "Observaciones", "R² ajustado"),
       c("Sí", n_obs(m_2018), r2_aj(m_2018)),
       c("Sí", n_obs(m_2021), r2_aj(m_2021)),
       c("Sí", n_obs(m_2024), r2_aj(m_2024))))
 
write_csv(tabla_modelos, "tablas/tabla_modelos.csv")
write_csv(tabla_espacial, "tablas/tabla_espacial.csv")
write_csv(tabla_robustez, "tablas/tabla_robustez.csv")
write_csv(tabla_anios, "tablas/tabla_por_anio.csv")
print(tabla_modelos, n = Inf, width = Inf)
print(tabla_espacial, n = Inf, width = Inf)
print(tabla_robustez, n = Inf, width = Inf)
print(tabla_anios, n = Inf, width = Inf)
 
#las mismas tablas en Word, como tablas reales (no imágenes)
#estilo: solo líneas horizontales, encabezados que explican cada columna
estrellas_nota <- "+ p < 0,1; * p < 0,05; ** p < 0,01; *** p < 0,001."
 
tabla_word <- function(tabla, titulo, encabezados, nota, n_ajuste) {
  #n_ajuste: cuántas filas de abajo son de ajuste (observaciones, R², etc.) 
  #para separarlas con una línea
  ft <- flextable(tabla)
  #encabezados ordenados de arriba hacia abajo 
  ft <- set_header_labels(ft, Variable = "")
  for (enc in rev(encabezados)) {
    ft <- add_header_row(ft, values = enc$textos, colwidths = enc$anchos)
  }
  ft |>
    set_caption(caption = as_paragraph(as_chunk(titulo, props = fp_text_default(
                  bold = TRUE, font.family = "Times New Roman", font.size = 11))),
                align_with_table = FALSE, fp_p = fp_par(text.align = "left", padding.bottom = 4)) |>
    add_footer_lines(c(nota, estrellas_nota)) |>
    border_remove() |>
    hline_top(part = "header", border = fp_border(width = 1.5)) |>
    hline_bottom(part = "header", border = fp_border(width = 0.75)) |>
    hline_bottom(part = "body", border = fp_border(width = 1.5)) |>
    hline(i = nrow(tabla) - n_ajuste, part = "body", border = fp_border(width = 0.75)) |>
    font(fontname = "Times New Roman", part = "all") |>
    fontsize(size = 10, part = "all") |>
    fontsize(size = 9, part = "footer") |>
    align(j = -1, align = "center", part = "all") |>
    align(j = 1, align = "left", part = "all") |>
    padding(padding.top = 1, padding.bottom = 1, part = "all") |>
    #ancho de una hoja carta
    width(j = 1, width = 2.3) |>
    width(j = -1, width = (6.5 - 2.3) / (ncol(tabla) - 1)) |>
    paginate(init = TRUE, hdr_ftr = TRUE)   #que la tabla no se corte entre páginas
}
 
ft5 <- tabla_word(tabla_modelos, "Tabla 5. Violencia y competitividad electoral municipal (MCO)",
                  list(list(textos = c("", "Variable dependiente: número efectivo de candidaturas"), anchos = c(1, 4))),
                  paste("Coeficientes de MCO; errores estándar agrupados por municipio entre paréntesis.",
                        "Las variables de violencia se miden como log(1 + eventos) en los seis meses previos a la elección."),
                  n_ajuste = 4)
 
ft6 <- tabla_word(tabla_espacial, "Tabla 6. Modelos espaciales",
                  list(list(textos = c("", "Variable dependiente: número efectivo de candidaturas"), anchos = c(1, 3)),
                       list(textos = c("", "MCO", "Rezago espacial", "Error espacial"), anchos = c(1, 1, 1, 1))),
                  paste("(1) corresponde al modelo 4 de la Tabla 5, con errores estándar agrupados por municipio.",
                        "(2) y (3) se estiman por máxima verosimilitud con una matriz de vecindad tipo queen estandarizada por filas,",
                        "que conecta a cada municipio con sus vecinos que votaron en la misma elección."),
                  n_ajuste = 6)
 
ft7 <- tabla_word(tabla_robustez, "Tabla 7. Pruebas de robustez: mediciones alternativas",
                  list(list(textos = c("", "VD: número efectivo de candidaturas (MCO)", "VD: conteo (Poisson)"),
                            anchos = c(1, 3, 1)),
                       list(textos = c("", "Violencia como presencia (0/1)", "VeB solo campañas", "VeB con policías", "N.º de candidaturas"),
                            anchos = c(1, 1, 1, 1, 1))),
                  paste("Errores estándar agrupados por municipio entre paréntesis.",
                        "(1): la violencia del crimen organizado y la político-criminal se miden como indicadores de presencia de al menos un evento.",
                        "(2): la violencia político-criminal incluye solo agresiones contra candidaturas y equipos de campaña.",
                        "(3): incluye también las agresiones contra policías.",
                        "(4): modelo de Poisson con el número de candidaturas que obtuvieron votos; los coeficientes están en escala logarítmica."),
                  n_ajuste = 4)
 
ft8 <- tabla_word(tabla_anios, "Tabla 8. Pruebas de robustez: modelos por elección",
                  list(list(textos = c("", "Variable dependiente: número efectivo de candidaturas"), anchos = c(1, 3)),
                       list(textos = c("", "2018", "2021", "2024"), anchos = c(1, 1, 1, 1))),
                  "Coeficientes de MCO con la especificación del modelo 4; errores estándar agrupados por municipio entre paréntesis.",
                  n_ajuste = 3)
 
save_as_docx(ft5, ft6, ft7, ft8, path = "tablas/tablas_modelos.docx",
             pr_section = prop_section(page_size = page_size(orient = "portrait")))
 
 
# 5. Valores predichos con el M4
# cambiamos solo la cantidad de eventos y dejamos el resto de las variables
# como están en cada municipio, ya después se promedia
 
eventos <- c(0, 1, 2, 5, 10, 20, 50, 100)
 
pred_h1 <- avg_predictions(m4, variables = list(ucdp_log = log1p(eventos)), vcov = ~ cvegeo) |>
  as_tibble() |>
  transmute(tipo = "En el propio municipio (H1)", eventos = round(expm1(ucdp_log)),
            nec = estimate, ic_inf = conf.low, ic_sup = conf.high)
 
pred_h2 <- avg_predictions(m4, variables = list(ucdp_vecinos_log = log1p(eventos)), vcov = ~ cvegeo) |>
  as_tibble() |>
  transmute(tipo = "Promedio en municipios vecinos (H2)", eventos = round(expm1(ucdp_vecinos_log)),
            nec = estimate, ic_inf = conf.low, ic_sup = conf.high)
#el round() es necesario, si no no da exactamente 10
 
predicciones <- bind_rows(pred_h1, pred_h2)
write_csv(mutate(predicciones, across(where(is.numeric), ~ round(.x, 3))), "tablas/predicciones.csv")
predicciones
 
#magnitud: cuánto cambia el NEC de 0 a 10 eventos y eso en desviaciones estándar
predicciones |>
  group_by(tipo) |>
  summarise(nec_0 = nec[eventos == 0], nec_10 = nec[eventos == 10]) |>
  mutate(diferencia = nec_10 - nec_0,
         en_desv_est = diferencia / sd(base$nec))
 
 
# 6. Figuras
 
azul <- "#2a78d6"
naranjo <- "#eb6834"
gris <- "#52514e"
 
tema <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 12),
        plot.subtitle = element_text(color = gris, size = 9),
        plot.caption = element_text(color = gris, hjust = 0, size = 8.5),
        axis.text = element_text(color = gris),
        panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"))
 
#Figura 4: NEC predicho
fig4 <- ggplot(predicciones, aes(x = eventos, y = nec)) +
  geom_ribbon(aes(ymin = ic_inf, ymax = ic_sup), fill = azul, alpha = 0.18) +
  geom_line(color = azul, linewidth = 0.8) +
  geom_point(color = azul, size = 2.4) +
  facet_wrap(~ tipo) +
  scale_x_continuous(trans = "log1p", breaks = eventos) +
  scale_y_continuous(labels = scales::label_number(accuracy = 0.1, decimal.mark = ",")) +
  labs(title = "NEC predicho según la violencia del crimen organizado",
       subtitle = "Modelo M4; promedio de las predicciones con IC 95%, manteniendo el resto de las variables como se observan",
       x = "Eventos de violencia en los 6 meses previos (escala logarítmica)",
       y = "Número efectivo de candidaturas predicho",
       caption = "Fuente: elaboración propia con datos del INE (SICEE), UCDP GED 26.1, Votar entre Balas e INEGI.") +
  tema
 
ggsave("figuras/fig4_nec_predicho.png", fig4, width = 8, height = 4.5, dpi = 300, bg = "white")
 
#Figura 5: los coeficientes de H1 y H2 en todos los modelos comparables
#(mismas variables en log, las versiones 0/1 y Poisson quedan fuera porque
#están en otra escala)
modelos_fig5 <- list("MCO (modelo 4)" = m4,
                     "Rezago espacial" = m_lag,
                     "Error espacial" = m_error,
                     "VeB solo campañas" = r2,
                     "VeB con policías" = r3,
                     "Solo 2018" = m_2018,
                     "Solo 2021" = m_2021,
                     "Solo 2024" = m_2024)
 
coefs_fig5 <- bind_rows(lapply(modelos_fig5, coeficientes), .id = "modelo") |>
  filter(variable %in% c("Violencia del crimen organizado", "Violencia en municipios vecinos")) |>
  mutate(panel = ifelse(variable == "Violencia del crimen organizado",
                        "Violencia en el propio municipio (H1)", "Violencia en municipios vecinos (H2)"),
         modelo = factor(modelo, levels = rev(names(modelos_fig5))),
         tipo = case_when(modelo == "MCO (modelo 4)" ~ "Principal",
                          modelo %in% c("Rezago espacial", "Error espacial") ~ "Espacial",
                          TRUE ~ "Robustez"),
         ic_inf = est - 1.96 * ee,
         ic_sup = est + 1.96 * ee)
 
fig5 <- ggplot(coefs_fig5, aes(x = est, y = modelo, color = tipo)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = gris) +
  geom_errorbar(aes(xmin = ic_inf, xmax = ic_sup), width = 0.2, orientation = "y") +
  geom_point(size = 2.6) +
  facet_wrap(~ panel) +
  scale_color_manual(values = c(Principal = "#0b0b0b", Espacial = naranjo, Robustez = azul),
                     breaks = c("Principal", "Espacial", "Robustez"), name = NULL) +
  scale_x_continuous(labels = scales::label_number(accuracy = 0.1, decimal.mark = ",")) +
  labs(title = "Coeficientes de la violencia en distintas especificaciones",
       subtitle = "Coeficiente e intervalo de confianza al 95%. A la izquierda de la línea punteada: menos competitividad",
       x = "Coeficiente (efecto sobre el NEC de un aumento de 1 en log(1 + eventos))", y = NULL,
       caption = paste0("No se incluyen la versión 0/1 ni el modelo de Poisson, porque sus coeficientes están en otra escala.\n",
                        "Fuente: elaboración propia con datos del INE (SICEE), UCDP GED 26.1, Votar entre Balas e INEGI.")) +
  tema +
  theme(legend.position = "bottom")
 
ggsave("figuras/fig5_coeficientes.png", fig5, width = 8, height = 4.8, dpi = 300, bg = "white")
