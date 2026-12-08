library(fpp3)
library(here)
library(readxl)
library(tidyverse)
library(lubridate)
library(dplyr)
library(fable)
library(feasts)
library(ggplot2)
library(dplyr)
library(scales)



#===================== FUNCIONES AUXILIARES =====================

# Funcion para dividir cronologicamente una serie temporal
# No realiza seleccion aleatoria de observaciones

train_test <- function(data, p_train = 0.80) {
  
  # Numero total de observaciones
  n <- nrow(data)
  
  # Numero de observaciones para entrenamiento
  n_train <- floor(p_train * n)
  
  # Crear las particiones respetando el orden temporal
  train <- data |> slice_head(n = n_train)
  test <- data |> slice_tail(n = n - n_train)
  
  # Devolver ambas bases
  return(list(
    train = train,
    test = test
  ))
}

#GENERAR GRAFICAS 


#===================== FUNCION PARA GRAFICAR PRONOSTICOS =====================


#===================== FUNCION PARA GRAFICAR PRONOSTICOS ====================

graficar_pronostico <- function(ajuste, nombre_modelo,
                                entrenamiento, prueba) {
  
  #---------------------------------------------------------------------------
  # 1. GENERAR PRONOSTICOS
  #---------------------------------------------------------------------------
  
  fc <- ajuste |>
    forecast(h = nrow(prueba)) |>
    hilo(level = 95) |>
    unpack_hilo("95%")
  
  
  #---------------------------------------------------------------------------
  # 2. PREPARAR DATOS
  #---------------------------------------------------------------------------
  
  fc_df <- fc |>
    as_tibble() |>
    left_join(
      prueba |>
        as_tibble() |>
        select(dia, fecha),
      by = "dia"
    ) |>
    rename(
      limite_inferior = `95%_lower`,
      limite_superior = `95%_upper`
    )
  
  datos_train <- entrenamiento |> as_tibble()
  datos_test <- prueba |> as_tibble()
  
  
  #---------------------------------------------------------------------------
  # 3. CONSTRUIR GRAFICA
  #---------------------------------------------------------------------------
  
  grafico <- ggplot() +
    
    # Intervalo de prediccion del 95%
    geom_ribbon(
      data = fc_df,
      aes(
        x = fecha,
        ymin = limite_inferior,
        ymax = limite_superior,
        fill = "Intervalo de prediccion (95%)"
      ),
      alpha = 0.25
    ) +
    
    # Separacion entre entrenamiento y prueba
    geom_vline(
      xintercept = as.numeric(min(datos_test$fecha)),
      linetype = "dashed",
      color = "gray40",
      linewidth = 0.6
    ) +
    
    # Datos de entrenamiento
    geom_line(
      data = datos_train,
      aes(
        x = fecha,
        y = cierre,
        color = "Datos de entrenamiento"
      ),
      linewidth = 0.6
    ) +
    
    # Valores reales
    geom_line(
      data = datos_test,
      aes(
        x = fecha,
        y = cierre,
        color = "Valores reales"
      ),
      linewidth = 0.8
    ) +
    
    geom_point(
      data = datos_test,
      aes(
        x = fecha,
        y = cierre,
        color = "Valores reales"
      ),
      size = 0.8
    ) +
    
    # Pronosticos
    geom_line(
      data = fc_df,
      aes(
        x = fecha,
        y = .mean,
        color = "Pronosticos"
      ),
      linewidth = 0.9
    ) +
    
    # Colores
    scale_color_manual(
      name = NULL,
      values = c(
        "Datos de entrenamiento" = "#34495E",
        "Valores reales" = "#E67E22",
        "Pronosticos" = "#C0392B"
      )
    ) +
    
    scale_fill_manual(
      name = NULL,
      values = c(
        "Intervalo de prediccion (95%)" = "#C0392B"
      )
    ) +
    
    # Eje temporal
    scale_x_date(
      date_breaks = "6 months",
      date_labels = "%b %Y"
    ) +
    
    # Etiquetas
    labs(
      title = paste("Pronostico del precio de cierre -", nombre_modelo),
      subtitle = "Estimacion con el 80% de entrenamiento y evaluacion sobre el 20% de prueba",
      x = "Fecha",
      y = "Precio de cierre (escala original)",
      caption = "Intervalo de prediccion del 95%. La linea vertical indica el inicio del periodo de prueba."
    ) +
    
    # Tema
    theme_minimal(base_size = 12) +
    
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "gray40"),
      axis.title = element_text(face = "bold"),
      axis.text = element_text(color = "gray25"),
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      plot.caption = element_text(color = "gray40", size = 8)
    )
  
  return(grafico)
}


#======================= ORGANIZACIÓN : PREPARACIÓN DE DATOS ===================

base <- read_xlsx(here("DATA", "Data_raw.xlsx"))

base <- as.data.frame(base)
names(base) <- c("fecha", "cierre", "apertura", "maximo",
                 "minimo", "volumen", "var_pct")

# modificar para correcta lectura 
base_t <- base |>
  mutate(fecha = ymd(fecha),
    multiplicador = case_when( str_detect(volumen, "K$") ~ 1e3, str_detect(volumen, "M$") ~ 1e6), #transformar a números 
    volumen = parse_number(volumen, locale = locale(decimal_mark = ",")) * multiplicador) |>
  select(-multiplicador) |> arrange(fecha)   # esto porque el excel viene en orden descendente 


#Dataframe a tsibble
petroleo0 <- base_t |> as_tsibble(index = fecha)

# ------- PROBLEMA ------- tenemos datos faltantes en fines de semana 

#Es un problema relacionado a la estructura más no falta de imputación de datos 

#Interpolación: suponemos comportamiento lineal fines de semana
#  autocorrelación
#  no se apega a la estructura de los datos 

#Datos semanales: se pierde el objeto de estudio 

#Datos de lunes a viernes 
petroleo <- petroleo0 |> filter(!wday(fecha, week_start = 1) %in% c(6, 7))

#Agregar indice para poder hacer descomposición STL 
petroleo <- petroleo |> arrange(fecha) |> mutate(dia = row_number()) |>
  as_tsibble(index = dia)

sum(is.na(petroleo$cierre)) #no hay observaciones vacías en nuestra variable de estudio

#-------- Tranformación box cox-----
lambda <- petroleo |>features(cierre, features = guerrero) |> pull(lambda_guerrero)
petroleo$BC <- box_cox(petroleo$cierre, lambda)


#===================== VISUALIZACIÓN: análisis exploratorio =================

#Grafica de la serie de tiempo 
petroleo |> autoplot(cierre) + labs(x = "Día de observación",
                                    y = "Precio", 
                                    title = "Serie de tiempo diaria del precio de cierre de petroleo", 
                                    subtitle = "05/08/2022 - 05/10/2026")

#Grafico de autocorrelación
petroleo |> ACF(cierre, lag_max = 50) |> autoplot() +
  labs(x = "retardo", y = "ACF", title = "Precio de cierre diario del petroleo")
#Los datos están fuertemente correlacionados 

#Descomposición STL
dcmp <- petroleo |> model(stl = STL(cierre ~ trend (window = 30) + season(period = 5, window = "periodic")))
dcmp |> components() |> autoplot() + labs(x = "Día de observación",
                                          y = "Precio", 
                                          title = "Serie de tiempo diaria del precio de cierre de petroleo", 
                                          subtitle = "Tendencia + estacionalidad")
#No se aprecia una tendencia fija 
# El residuo se asemeja a un ruido blanco


#------------Grafica de la serie de tiempo  con datos transformados -------------
petroleo |> autoplot(BC) + labs(x = "Día de observación",
                                y = "Precio", 
                                title = "Serie de tiempo diaria del precio de cierre de petroleo (Box Cox)", 
                                subtitle = "05/08/2022 - 05/10/2026")

#Grafico de autocorrelación
petroleo |> ACF(BC, lag_max = 50) |> autoplot() +
  labs(x = "retardo", y = "ACF", title = "Precio de cierre diario del petroleo (Box Cox)")
#Los datos están fuertemente correlacionados 

#Descomposición STL
dcmp <- petroleo |> model(stl = STL(BC ~ trend () + season(period = 5, window = "periodic")))
dcmp |> components() |> autoplot() + labs(x = "Día de observación",
                                          y = "Precio", 
                                          title = "Serie de tiempo diaria del precio de cierre de petroleo (Box Cox)", 
                                          subtitle = "Tendencia + estacionalidad")

# ===================== ESPECIFICACIÓN  =================

#------------- MODELO DE MEDIA ---------------

media<- petroleo |> model(MEAN(cierre))
gg_tsresiduals(media) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo MEDIA")

mediaBC<- petroleo |> model(MEAN(BC))
gg_tsresiduals(mediaBC) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo MEDIA (Box Cox)")


# ------ MODELO DE TENDENCIA --------------------------

tend<- petroleo |> model(TSLM(cierre ~ trend())) 
gg_tsresiduals(tend) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo de tendencia")


tendBC<- petroleo |> model(TSLM(BC ~ trend())) 
gg_tsresiduals(tendBC) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo de tendencia (Box Cox)")


#------- MODELO NAIVE -----------------------

naive_model<- petroleo |> model(NAIVE(cierre)) 
gg_tsresiduals(naive_model) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo NAIVE")


naiveBC_model<- petroleo |> model(NAIVE(BC)) 
gg_tsresiduals(naiveBC_model) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo NAIVE (Box Cox)")

#------- MODELO DERIVA -------------------

drift<- petroleo |> model(RW(cierre ~  drift())) 
gg_tsresiduals(drift) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo deriva ")

driftBC<- petroleo |> model(RW(BC ~ drift())) 
gg_tsresiduals(driftBC) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo deriva (Box Cox)")


#------- MODELO SNAIVE ------------------------
snaive_model<- petroleo |> model(SNAIVE(cierre  ~ lag(5))) 
gg_tsresiduals(snaive_model) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo SNAIVE")


snaiveBC_model<- petroleo |> model(SNAIVE(BC  ~ lag(5))) 
gg_tsresiduals(snaiveBC_model) + labs(x = "Día de observación", y = "Residuos de innovación", title = "Residuos del modelo SNAIVE (Box Cox)")


#===================== AJUSTAR  =========================

# Aplicar la funcion a la serie de precios del petroleo
particiones <- train_test(petroleo, p_train = 0.80)

# Extraer las bases de entrenamiento y prueba
entrenamiento <- particiones$train
prueba <- particiones$test

#========================= EVALUAR: entrenar modelo ==============================


# Estimar lambda exclusivamente con los datos de entrenamiento
lambda_train <- entrenamiento |>
  features(cierre, features = guerrero) |>
  pull(lambda_guerrero)

# Consultar el valor obtenido
lambda_train


# -------MODELO DE TENDENCIA---------

tend_train <- entrenamiento |> model( tendencia = TSLM(cierre ~ trend() + season(5)))

grafico_tendencia <- graficar_pronostico(ajuste = tend_train,nombre_modelo = "Tendencia",
  entrenamiento = entrenamiento,prueba = prueba)

tendBC_train <- entrenamiento |>model(tendenciaBC = TSLM(box_cox(cierre, lambda_train) ~ trend() + season(5)))

grafico_tendenciaBC <- graficar_pronostico(tendBC_train,"Tendencia Box-Cox",entrenamiento,prueba)


#------ MODELO DE NAIVE ---
naive_train <- entrenamiento |> model( naive = NAIVE(cierre))

grafico_naive <- graficar_pronostico(ajuste = naive_train,nombre_modelo = "NAIVE",
                                         entrenamiento = entrenamiento,prueba = prueba)

naiveBC_train <- entrenamiento |>model(naiveBC = NAIVE(box_cox(cierre, lambda_train)))

grafico_naiveBC <- graficar_pronostico(ajuste = naiveBC_train,nombre_modelo = "NAIVE Box Cox",
                                       entrenamiento = entrenamiento,prueba = prueba)


#--------- MODELO SNAIVE ------------
snaive_train <- entrenamiento |> model(SNAIVE(cierre  ~ lag(5))) 
snaiveBC_train <- entrenamiento |> model(snaiveBC = SNAIVE(box_cox(cierre, lambda_train) ~ lag(5)))


grafico_snaive <- graficar_pronostico(ajuste = snaive_train, nombre_modelo = "SNAIVE", 
                                      entrenamiento = entrenamiento, prueba = prueba)

grafico_snaiveBC <- graficar_pronostico(ajuste = snaiveBC_train, nombre_modelo = "SNAIVE Box Cox", 
                                        entrenamiento = entrenamiento, prueba = prueba)

# ---------- MODELO DERIVA ------------
deriva_train <- entrenamiento |>  model(RW(cierre ~  drift())) 
derivaBC_train <- entrenamiento |> model(derivaBC = RW(box_cox(cierre, lambda_train) ~ drift()))

grafico_deriva <- graficar_pronostico(ajuste = deriva_train, nombre_modelo = "DERIVA", 
                                      entrenamiento = entrenamiento, prueba = prueba)

grafico_derivaBC <- graficar_pronostico(ajuste = derivaBC_train, nombre_modelo = "DERIVA Box Cox", 
                                        entrenamiento = entrenamiento, prueba = prueba)

#Notamos que ninguno de estos modelos nos ofrecen una buena predicción. El menos peor 
# es el modelo naive 


grafico_tendencia
grafico_tendenciaBC

grafico_naive
grafico_naiveBC

grafico_deriva
grafico_derivaBC

grafico_snaive
grafico_snaiveBC

#================== ¿Cuál es mejor SNAIVE o NAIVE? ============================


#================ COMPARACION NAIVE Y SNAIVE CON BOX-COX ======================

# Estimar los modelos con transformacion Box-Cox

modelos_BC <- entrenamiento |>
  model(NAIVE_BC = NAIVE(box_cox(cierre, lambda_train)),SNAIVE_BC = SNAIVE( box_cox(cierre, lambda_train) ~ lag(5)))

pronosticos_BC <- modelos_BC |>forecast(h = nrow(prueba))

# Se proporciona la base completa para que MASE
# pueda utilizar los datos de entrenamiento como referencia.
# .period = 1 establece el mismo escalamiento no estacional
# para ambos modelos.

resultados_BC <- pronosticos_BC |>accuracy(data = petroleo,.period = 1) |>
  select(.model,RMSE,MAE, MAPE,MASE) |>arrange(RMSE)

resultados_BC


#========================== PREDICCIÓN ==============================0

#Elegimos el NAIVE, supera a alternativas más elaboradas porque los precios del 
# petróleo presentan movimientos difíciles de anticipar a partir de patrones históricos simples
# y a partir de los modelos de entrenamiento vemos que es el más 

#Notamos que no hay mejoras relevantes entre NAIVE y SNAIVE al comparar los resultados 

#Usamos SNAIVE para la predicción, teniendo en cuenta que el STL arroja
# un gráfico con patrones en la estacionalidad

# ----PREDICCIÓN-------

prediccion <- petroleo |> model(NAIVE(box_cox(cierre, lambda))) |> forecast(h = 20)


#GRAFICA 

datos_historicos <- petroleo |>arrange(dia) |>slice_tail(n = 100) |>as_tibble()


datos_prediccion <- prediccion |> hilo(level = 95) |>unpack_hilo("95%") |>
  as_tibble() |>arrange(dia)



ultimo_dato <- datos_historicos |> slice_tail(n = 1) |>transmute(dia,valor = cierre)

linea_prediccion <- datos_prediccion |> transmute(dia, valor = .mean ) |>
  bind_rows(ultimo_dato) |> arrange(dia)


# Seleccionar seis fechas distribuidas entre las 100 observaciones
posiciones_historicas <- unique(round(seq(1, nrow(datos_historicos), length.out = 6)))

# Obtener las fechas correspondientes
marcas_historicas <- datos_historicos |> slice(posiciones_historicas)

# Seleccionar los horizontes 1, 5 y 10 de prediccion
posiciones_futuras <- unique( c(ceiling(nrow(datos_prediccion) / 2), nrow(datos_prediccion)))

marcas_futuras <- datos_prediccion |>slice(posiciones_futuras)

# Combinar las posiciones y etiquetas
marcas_eje <- c(marcas_historicas$dia,marcas_futuras$dia)

etiquetas_eje <- c(format(marcas_historicas$fecha, "%d/%m/%Y"),
                   paste0("+", seq_len(nrow(datos_prediccion))[posiciones_futuras ]))


grafico_naive <- ggplot() + geom_ribbon(data = datos_prediccion,
    aes(x = dia,ymin = `95%_lower`,ymax = `95%_upper`,fill = "Intervalo de predicción (95%)"),
    alpha = 0.25) +geom_line( data = datos_historicos,
    aes(x = dia,y = cierre, color = "Precio observado"),linewidth = 0.85) +
  
  geom_line(data = linea_prediccion,aes(x = dia,y = valor, color = "Pronóstico NAIVE"),
    linewidth = 1) +
  
  geom_point(data = datos_prediccion,aes(x = dia,y = .mean, color = "Pronóstico NAIVE"),
    size = 2) +
  
  geom_vline(xintercept = max(datos_historicos$dia) + 0.5,color = "gray35",linetype = "dashed",
    linewidth = 0.7) +
  
  scale_color_manual(name = NULL,values = c( "Precio observado" = "#34495E","Pronóstico NAIVE" = "#C0392B")) +
  
  scale_fill_manual(name = NULL,values = c("Intervalo de predicción (95%)" = "#C0392B")) +
  
  scale_x_continuous(
    breaks = marcas_eje,
    labels = etiquetas_eje,
    expand = expansion(mult = c(0.01, 0.04))
  ) +
  
  # Titulos y etiquetas
  labs(
    title = "Pronóstico del precio de cierre del petróleo",
    subtitle = "Modelo NAIVE | Horizonte de predicción: 20 observaciones",
    x = "Fecha de observación",
    y = "Precio de cierre") +
  
  # Tema visual
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      color = "#1D2939"
    ),
    plot.subtitle = element_text(
      size = 10.5,
      color = "gray40"
    ),
    axis.title = element_text(
      face = "bold",
      color = "#34495E"
    ),
    axis.text = element_text(
      color = "#475467",
      size = 9
    ),
    legend.position = "bottom",
    legend.text = element_text(size = 9),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(
      color = "gray45",
      size = 8,
      hjust = 0
    ),
    plot.title.position = "plot",
    legend.box = "horizontal"
  )

# Mostrar grafica
grafico_naive

