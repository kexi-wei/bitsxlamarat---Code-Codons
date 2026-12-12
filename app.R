# ============================================================
#  MS Companion v2 – prototip Shiny per predir el malestar en
#  esclerosi múltiple (EM).
#  PROTOTIP DE RECERCA / DOCENT: els coeficients per defecte NO
#  estan validats clínicament i l'app NO és un producte sanitari.
#
#  Paquets: shiny bslib DBI RPostgres pool sodium dplyr tidyr ggplot2 DT
#           jsonlite httr2   (opcionals: lme4, emayili)
#
#  Base de dades: PostgreSQL, compartida entre tots els dispositius.
#  Variables d'entorn OBLIGATÒRIES:
#    PGHOST, PGDATABASE, PGUSER, PGPASSWORD   (PGPORT, def. 5432)
#  Opcionals:
#    MSAPP_TZ               zona horària (def. Europe/Madrid)
#    MSAPP_SALT             sal per pseudonimitzar IDs per a investigadors
#    MSAPP_RESEARCHER_CODE  codi per registrar-se com a investigador
#                           (si no hi és, el registre d'investigadors queda tancat)
#    MSAPP_SMTP_HOST/PORT/USER/PASS/FROM   per enviar correus (emayili)
# ============================================================

library(shiny)
library(bslib)
library(DBI)
library(RPostgres) 
library(pool)
library(sodium)
library(dplyr)
library(tidyr) 
library(ggplot2) 
library(DT)
library(jsonlite) 
library(httr2)


`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

TODAY <- function() as.Date(format(Sys.time(), tz = Sys.getenv("MSAPP_TZ", "Europe/Madrid")))

# 1. Base de dades (PostgreSQL) 


variables_db <- c("PGHOST", "PGDATABASE", "PGUSER", "PGPASSWORD")


variables_faltants <- variables_db[
  !nzchar(Sys.getenv(variables_db))
]

if (length(variables_faltants) > 0) {
  stop(
    "Falten aquestes dades per connectar amb la base de dades: ",
    paste(variables_faltants, collapse = ", ")
  )
}


# Creem el pool de connexions per poder reutilitzar les connexions
# amb la base de dades sense haver-ne d'obrir una de nova cada vegada.



con <- pool::dbPool(
  drv = RPostgres::Postgres(),
  host = Sys.getenv("PGHOST"),
  port = as.integer(Sys.getenv("PGPORT", "5432")),
  dbname = Sys.getenv("PGDATABASE"),
  user = Sys.getenv("PGUSER"),
  password = Sys.getenv("PGPASSWORD"),
  sslmode = "require",
  bigint = "integer",
  minSize = 1,
  maxSize = 5
)


# Quan s'aturi l'aplicació, tanquem les connexions obertes.

onStop(function() {
  pool::poolClose(con)
})

# CREACIÓ DE LES TAULES

# Cada usuari té un compte amb les seves dades d'accés,
# el seu rol i la informació necessària per gestionar el compte.


dbExecute(con, "CREATE TABLE IF NOT EXISTS users (

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS users (
            id SERIAL PRIMARY KEY,
            username TEXT UNIQUE,
            email TEXT UNIQUE,
            nom TEXT,
            pw TEXT,
            role TEXT,
            colegiat TEXT,
            terms_at TEXT,
            share_stats INTEGER DEFAULT 0,
            reset_hash TEXT,
            reset_expires DOUBLE PRECISION,
            reset_tries INTEGER DEFAULT 0
          )
          ")


# Aquesta taula guarda la informació del perfil de cada usuari,
# incloent-hi dades personals, geogràfiques i clíniques.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS profile (
            user_id INTEGER PRIMARY KEY,
            altura DOUBLE PRECISION,
            edat INTEGER,
            sexe TEXT,
            pes DOUBLE PRECISION,
            localitat TEXT,
            lat DOUBLE PRECISION,
            lon DOUBLE PRECISION,
            tipus_em TEXT,
            anys_dx INTEGER,
            antecedents TEXT,
            genetica TEXT,
            sens_calor INTEGER,
            sanitari_id INTEGER
          )
          ")


# Aquí guardem el seguiment diari de cada usuari:
# descans, estrès, activitat física, símptomes i dades ambientals.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS daily (
            user_id INTEGER,
            data TEXT,
            son DOUBLE PRECISION,
            estres DOUBLE PRECISION,
            activitat DOUBLE PRECISION,
            cigarretes DOUBLE PRECISION,
            refredat INTEGER,
            febre_temp DOUBLE PRECISION,
            infeccio INTEGER,
            canvi_loc INTEGER,
            temp DOUBLE PRECISION,
            humitat DOUBLE PRECISION,
            pm25 DOUBLE PRECISION,
            pred DOUBLE PRECISION,
            reportat DOUBLE PRECISION,
            PRIMARY KEY (user_id, data)
          )
          ")


# En aquesta taula guardem les prediccions generades pel model
# i els valors que l'usuari acaba reportant.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS forecasts (
            user_id INTEGER,
            target_date TEXT,
            pred_raw DOUBLE PRECISION,
            pred_cal DOUBLE PRECISION,
            sd DOUBLE PRECISION,
            reportat DOUBLE PRECISION,
            rating INTEGER,
            direccio INTEGER,
            PRIMARY KEY (user_id, target_date)
          )
          ")


# Aquesta taula permet guardar notes escrites pels professionals
# o altres usuaris autoritzats sobre els pacients.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS notes (
            id SERIAL PRIMARY KEY,
            patient_id INTEGER,
            author_id INTEGER,
            data TEXT,
            text TEXT,
            visible INTEGER DEFAULT 1
          )
          ")


# Aquí es registren les despeses de cada usuari,
# amb la seva categoria, quantitat i possibles comentaris.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS expenses (
            id SERIAL PRIMARY KEY,
            user_id INTEGER,
            data TEXT,
            categoria TEXT,
            quantitat DOUBLE PRECISION,
            nota TEXT
          )
          ")


# Finalment, guardem la informació relacionada amb el model
# predictiu de cada usuari.

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS model (
            user_id INTEGER PRIMARY KEY,
            m TEXT,
            prec TEXT,
            n INTEGER
          )
          ")



# ADAPTAR LES CONSULTES AL FORMAT DE POSTGRESQL

# A les consultes utilitzarem ? per indicar on van els valors.
# Aquesta funció els transforma en els paràmetres que necessita
# PostgreSQL: $1, $2, $3, etc.

.pg <- function(sql) {

  # Comptem quants interrogants hi ha a la consulta.
  n <- lengths(
    regmatches(
      sql,
      gregexpr("?", sql, fixed = TRUE)
    )
  )

  # Substituïm cada interrogant pel número corresponent.
  for (i in seq_len(n)) {
    sql <- sub(
      "?",
      paste0("$", i),
      sql,
      fixed = TRUE
    )
  }

  return(sql)
}

# 4. FUNCIÓ PER CONSULTAR INFORMACIÓ


# Utilitzarem q() quan vulguem recuperar dades de la base de dades.
# Els valors es passen per separat per evitar haver-los d'afegir
# directament dins de la consulta SQL.

q <- function(sql, ...) {

  # Guardem els valors que volem passar a la consulta.
  params <- list(...)

  # Si hi ha paràmetres, adaptem la consulta a PostgreSQL
  # i l'executem amb aquests valors.
  if (length(params) > 0) {

    return(
      dbGetQuery(
        con,
        .pg(sql),
        params = params
      )
    )

  } else {

    # Si no hi ha paràmetres, executem directament la consulta.
    return(
      dbGetQuery(con, sql)
    )
  }
}



# FUNCIÓ PER MODIFICAR INFORMACIÓ


# Quan vulguem inserir, actualitzar o eliminar dades,
# utilitzarem ex() en lloc de q().

ex <- function(sql, ...) {

  # Recollim els valors que s'han de passar a la consulta.
  params <- list(...)

  # Si hi ha valors, adaptem els interrogants al format
  # de PostgreSQL abans d'executar la instrucció.
  if (length(params) > 0) {

    return(
      dbExecute(
        con,
        .pg(sql),
        params = params
      )
    )

  } else {

    # Si no cal passar cap valor, executem directament la consulta.
    return(
      dbExecute(con, sql)
    )
  }
}



# ============================================================
# MODEL PREDICTIU DE MALESTAR DIARI
# Regressió lineal bayesiana
#
# Objectiu:
# Predir el nivell de malestar d'un usuari (escala 0-10)
# a partir de les seves dades personals i ambientals.
#
# El model aprèn progressivament quan rep nous registres
# del malestar real comunicat per l'usuari.
# ============================================================


# ------------------------------------------------------------
# 1. DEFINICIÓ DE LES VARIABLES DEL MODEL
# ------------------------------------------------------------

# Variables que utilitza el model per calcular el malestar.
# Cada variable té associat un coeficient matemàtic.

variables_model <- c(
  "Intercepció",
  "Son (h vs 7,5)",
  "Estrès (0-10)",
  "Activitat (vs 30 min)",
  "Tabac (per 10 cigarretes)",
  "Refredat (per nivell)",
  "Febre (per °C > 37)",
  "Infecció (per nivell)",
  "Canvi de localitat",
  "Calor (> 24 °C)",
  "Humitat (vs 50 %)",
  "PM2.5 (per 10 µg/m³ > 10)"
)


# ------------------------------------------------------------
# 2. CONFIGURACIÓ INICIAL DEL MODEL
# ------------------------------------------------------------

# Coeficients inicials orientatius.
# Els valors positius augmenten la predicció.
# Els valors negatius la redueixen.

coeficients_inicials <- c(
  3.0,    # Intercepció
  -0.5,   # Son
  0.35,   # Estrès
  -0.4,   # Activitat física
  0.5,    # Tabac
  0.4,    # Refredat
  1.0,    # Febre
  0.7,    # Infecció
  0.3,    # Canvi de localitat
  0.6,    # Calor
  0.2,    # Humitat
  0.15    # Contaminació PM2.5
)

# Si existeix un fitxer amb coeficients nous,
# el model utilitza aquests valors en lloc dels inicials.

if (file.exists("prior_betas.csv")) {

  dades_coeficients <- read.csv(
    "prior_betas.csv",
    stringsAsFactors = FALSE
  )

  if (all(variables_model %in% dades_coeficients$feature)) {

    coeficients_inicials <- dades_coeficients$beta[
      match(variables_model, dades_coeficients$feature)
    ]

  }
}


# Paràmetres estadístics del model.

precisio_inicial <- 4

variancia_errors <- 1.5

pes_model_global <- 0.2


# ------------------------------------------------------------
# 3. PREPARACIÓ DE LES DADES PERSONALS I AMBIENTALS
# ------------------------------------------------------------

# Aquesta funció transforma les respostes de l'usuari
# en valors numèrics que el model pot interpretar.

crear_variables_usuari <- function(
    hores_son,
    nivell_estres,
    minuts_activitat,
    nombre_cigarretes,
    nivell_refredat,
    temperatura_febre,
    nivell_infeccio,
    ha_canviat_localitat,
    temperatura_ambient,
    humitat_ambient,
    contaminacio_pm25,
    sensibilitat_calor = 0
) {

  # Les persones sensibles a la calor tenen un factor
  # de sensibilitat diferent dins del model.

  factor_calor <- if (isTRUE(as.logical(sensibilitat_calor))) {
    1.5
  } else {
    0.5
  }

  # Transformació de totes les variables.
  # Els valors de referència es mantenen iguals
  # que en la versió original.

  variables_usuari <- c(

    1,

    hores_son - 7.5,

    nivell_estres,

    (minuts_activitat - 30) / 30,

    min(nombre_cigarretes, 40) / 10,

    nivell_refredat,

    max((temperatura_febre %||% 37) - 37, 0),

    nivell_infeccio,

    as.numeric(ha_canviat_localitat),

    max(temperatura_ambient - 24, 0) / 5 * factor_calor,

    (humitat_ambient - 50) / 20,

    max(contaminacio_pm25 - 10, 0) / 10

  )

  return(variables_usuari)
}


# ------------------------------------------------------------
# 4. IDENTIFICACIÓ DE SÍMPTOMES I MALALTIES
# ------------------------------------------------------------

# Aquesta funció interpreta les opcions seleccionades
# per l'usuari a l'aplicació.

obtenir_dades_malaltia <- function(
    simptomes_seleccionats,
    intensitat_refredat,
    temperatura_febre,
    intensitat_infeccio
) {

  dades_malaltia <- list(

    refredat = if ("Refredat" %in% simptomes_seleccionats) {
      as.numeric(intensitat_refredat %||% 1)
    } else {
      0
    },

    febre = if ("Febre" %in% simptomes_seleccionats) {
      as.numeric(temperatura_febre %||% 38)
    } else {
      NA_real_
    },

    infeccio = if ("Infeccio" %in% simptomes_seleccionats) {
      as.numeric(intensitat_infeccio %||% 1)
    } else {
      0
    }

  )

  return(dades_malaltia)
}


# ------------------------------------------------------------
# 5. CÀLCUL DELS COEFICIENTS GLOBALS
# ------------------------------------------------------------

# Aquesta funció consulta els models dels usuaris
# que han acceptat compartir estadístiques.
#
# Només es tenen en compte els usuaris amb un mínim
# de set observacions registrades.

calcular_coeficients_globals <- function(sexe = NA) {

  usuaris_compartits <- dbGetQuery(
    con,
    "SELECT model.m AS coeficients,
profile.sexe AS sexe
FROM model
JOIN users ON users.id = model.user_id
LEFT JOIN profile ON profile.user_id = users.id
WHERE users.share_stats = 1
AND model.n >= 7"
  )

  # Si no hi ha prou informació compartida,
  # es mantenen els coeficients inicials.

  if (nrow(usuaris_compartits) == 0) {
    return(coeficients_inicials)
  }

  # Recuperem els coeficients de cada usuari.

  models_usuaris <- do.call(
    rbind,
    lapply(
      usuaris_compartits$coeficients,
      fromJSON
    )
  )

  # Calculem la mitjana dels coeficients.

  mitjana_global <- colMeans(models_usuaris)

  # Si hi ha almenys tres usuaris d'un mateix sexe,
  # es calcula una intercepció específica per al grup.

  if (!is.na(sexe) &&
      sum(usuaris_compartits$sexe == sexe, na.rm = TRUE) >= 3) {

    usuaris_grup <- which(usuaris_compartits$sexe == sexe)

    mitjana_global[1] <- mean(
      models_usuaris[usuaris_grup, 1]
    )
  }

  # Combinem els coeficients inicials i els globals.

  coeficients_combinats <-
    (1 - pes_model_global) * coeficients_inicials +
    pes_model_global * mitjana_global

  return(coeficients_combinats)
}


# ------------------------------------------------------------
# 6. RECUPERACIÓ O CREACIÓ DEL MODEL INDIVIDUAL
# ------------------------------------------------------------

# Cada usuari té el seu propi model.
#
# Si encara no existeix, es crea a partir dels
# coeficients inicials i de la informació global.

obtenir_model_usuari <- function(id_usuari) {

  model_guardat <- q(
    "SELECT * FROM model WHERE user_id = ?",
    id_usuari
  )

  # Cas 1: l'usuari encara no té cap model.

  if (nrow(model_guardat) == 0) {

    sexe_usuari <- q(
      "SELECT sexe FROM profile WHERE user_id = ?",
      id_usuari
    )$sexe

    sexe_usuari <- if (length(sexe_usuari)) {
      sexe_usuari[1]
    } else {
      NA
    }

    return(
      list(
        mitjana = calcular_coeficients_globals(sexe_usuari),
        precisio = diag(
          precisio_inicial,
          length(coeficients_inicials)
        ),
        nombre_observacions = 0L
      )
    )
  }

  # Cas 2: recuperem el model que ja existeix.

  return(
    list(
      mitjana = fromJSON(model_guardat$m),
      precisio = matrix(
        fromJSON(model_guardat$prec),
        nrow = length(coeficients_inicials)
      ),
      nombre_observacions = model_guardat$n
    )
  )
}


# ------------------------------------------------------------
# 7. ACTUALITZACIÓ DEL MODEL AMB NOVES OBSERVACIONS
# ------------------------------------------------------------

# Aquesta funció és la responsable de l'aprenentatge.
#
# Rep les variables del dia i el malestar real reportat.
# Amb aquesta informació actualitza els coeficients
# mitjançant regressió lineal bayesiana.

actualitzar_model_usuari <- function(
    id_usuari,
    variables_usuari,
    malestar_real
) {

  # Recuperem el model actual.

  model_actual <- obtenir_model_usuari(id_usuari)

  # Actualitzem la precisió dels coeficients.

  nova_precisio <-
    model_actual$precisio +
    tcrossprod(variables_usuari) / variancia_errors

  # Calculem els nous coeficients.

  nous_coeficients <- solve(
    nova_precisio,

    model_actual$precisio %*% model_actual$mitjana +
      variables_usuari * malestar_real / variancia_errors
  )

  # Guardem els resultats a la base de dades.

  ex(
    "INSERT INTO model (user_id, m, prec, n)
VALUES (?, ?, ?, ?)
ON CONFLICT (user_id)
DO UPDATE SET
m = EXCLUDED.m,
prec = EXCLUDED.prec,
n = EXCLUDED.n",

    id_usuari,

    as.character(
      toJSON(as.numeric(nous_coeficients), digits = NA)
    ),

    as.character(
      toJSON(as.numeric(nova_precisio), digits = NA)
    ),

    model_actual$nombre_observacions + 1L
  )
}


# ------------------------------------------------------------
# 8. PREDICCIÓ DEL NIVELL DE MALESTAR
# ------------------------------------------------------------

# Aquesta funció calcula el malestar esperat
# a partir del model individual i de les dades del dia.

predir_malestar <- function(model, variables_usuari) {

  # Predicció mitjana.

  malestar_prediccio <- sum(
    model$mitjana * variables_usuari
  )

  # Càlcul de la incertesa de la predicció.

  variancia_prediccio <-
    variancia_errors +
    as.numeric(
      t(variables_usuari) %*%
        solve(model$precisio, variables_usuari)
    )

  desviacio_estandard <- sqrt(variancia_prediccio)

  # El resultat sempre ha d'estar entre 0 i 10.

  malestar_prediccio <- min(
    max(malestar_prediccio, 0),
    10
  )

  return(
    list(
      malestar = malestar_prediccio,
      incertesa = desviacio_estandard
    )
  )
}


# ------------------------------------------------------------
# 9. ANÀLISI DELS ERRORS DE PREDICCIONS ANTERIORS
# ------------------------------------------------------------

# Aquesta funció compara les prediccions anteriors
# amb els valors reals comunicats pels usuaris.
#
# Només utilitza les últimes 30 prediccions disponibles.

calcular_calibratge <- function(id_usuari) {

  historial <- q(
    "SELECT pred_raw, reportat, rating, direccio
FROM forecasts
WHERE user_id = ?
  AND reportat IS NOT NULL
ORDER BY target_date DESC
LIMIT 30",
    id_usuari
  )

  nombre_registres <- nrow(historial)

  # Si no hi ha historial, no podem calcular errors.

  if (nombre_registres == 0) {

    return(
      list(
        biaix = 0,
        error_rmse = NA_real_,
        error_mae = NA_real_,
        valoracio = NA_real_,
        nombre_registres = 0
      )
    )
  }

  # Diferència entre el valor real i la predicció.

  errors <- historial$reportat - historial$pred_raw

  # Les dades més recents tenen més pes.

  pesos <- 0.9^(seq_len(nombre_registres) - 1)

  # Calculem el biaix amb una correcció
  # per evitar ajustos excessius amb poques dades.

  biaix <- sum(pesos * errors) / (sum(pesos) + 3)

  # Error quadràtic mitjà.

  error_rmse <- sqrt(mean(errors^2))

  # Error absolut mitjà.

  error_mae <- mean(abs(errors))

  # Valoració mitjana, si existeix.

  valoracio <- if (any(!is.na(historial$rating))) {
    mean(historial$rating, na.rm = TRUE)
  } else {
    NA_real_
  }

  return(
    list(
      biaix = biaix,
      error_rmse = error_rmse,
      error_mae = error_mae,
      valoracio = valoracio,
      nombre_registres = nombre_registres
    )
  )
}


# ------------------------------------------------------------
# 10. PREDICCIÓ FINAL PER A L'ENDEMÀ
# ------------------------------------------------------------

# Aquesta és la funció principal que utilitza l'aplicació.
#
# Combina:
# - El model individual.
# - Les dades planificades per a l'endemà.
# - Els errors de prediccions anteriors.
#
# Retorna el malestar estimat i la seva incertesa.

predir_malestar_dema <- function(
    id_usuari,
    variables_dema
) {

  # Recuperem el model de l'usuari.

  model_usuari <- obtenir_model_usuari(id_usuari)

  # Calculem la predicció inicial.

  prediccio_inicial <- predir_malestar(
    model_usuari,
    variables_dema
  )

  # Analitzem els errors anteriors.

  calibratge <- calcular_calibratge(id_usuari)

  # Corregim la predicció segons el biaix històric.

  malestar_ajustat <- min(
    max(
      prediccio_inicial$malestar + calibratge$biaix,
      0
    ),
    10
  )

  # Ajustem la incertesa.
  #
  # Amb cinc o més registres, utilitzem com a mínim
  # l'error RMSE observat.
  #
  # Amb menys registres, augmentem la incertesa un 15 %.

  incertesa_ajustada <- if (
    calibratge$nombre_registres >= 5
  ) {

    max(
      prediccio_inicial$incertesa,
      calibratge$error_rmse
    )

  } else {

    prediccio_inicial$incertesa * 1.15

  }

  # Retornem tots els resultats necessaris.

  return(
    list(
      malestar_predir = malestar_ajustat,
      incertesa = incertesa_ajustada,
      prediccio_original = prediccio_inicial$malestar,
      calibratge = calibratge
    )
  )
}


# ------------------------------------------------------------
# 3.1. Buscar les coordenades d'una localitat
# ------------------------------------------------------------

# A partir del nom d'una ciutat, obtenim la seva latitud
# i longitud utilitzant el servei de geolocalització d'Open-Meteo.

geocode <- function(city) {

  tryCatch({

    resposta <- request(
      "https://geocoding-api.open-meteo.com/v1/search"
    ) |>
      req_url_query(
        name = city,
        count = 1,
        language = "ca"
      ) |>
      req_timeout(8) |>
      req_perform() |>
      resp_body_json()

    # Retornem les coordenades de la primera localitat trobada.

    list(
      lat = resposta$results[[1]]$latitude,
      lon = resposta$results[[1]]$longitude
    )

  }, error = function(e) {

    # Si no podem trobar la localitat o falla la petició,
    # retornem NULL.

    return(NULL)
  })
}


# ------------------------------------------------------------
# 3.2. Obtenir les condicions ambientals actuals
# ------------------------------------------------------------

# Aquesta funció consulta Open-Meteo per obtenir la temperatura,
# la humitat, la pressió atmosfèrica i la concentració de PM2.5
# d'una ubicació determinada.

fetch_env <- function(lat, lon) {

  tryCatch({

    # Primer obtenim les dades meteorològiques actuals.

    resposta_meteo <- request(
      "https://api.open-meteo.com/v1/forecast"
    ) |>
      req_url_query(
        latitude = lat,
        longitude = lon,
        current = "temperature_2m,relative_humidity_2m,surface_pressure"
      ) |>
      req_timeout(8) |>
      req_perform() |>
      resp_body_json()


    # Després consultem la qualitat de l'aire per obtenir
    # la concentració actual de partícules PM2.5.

    resposta_aire <- tryCatch({

      request(
        "https://air-quality-api.open-meteo.com/v1/air-quality"
      ) |>
        req_url_query(
          latitude = lat,
          longitude = lon,
          current = "pm2_5"
        ) |>
        req_timeout(8) |>
        req_perform() |>
        resp_body_json()

    }, error = function(e) NULL)


    # Agrupem totes les dades en una única llista.
    # Si no tenim informació sobre les PM2.5, guardem NA.

    list(
      temp = resposta_meteo$current$temperature_2m,
      hum = resposta_meteo$current$relative_humidity_2m,
      pres = resposta_meteo$current$surface_pressure,
      pm25 = resposta_aire$current$pm2_5 %||% NA_real_
    )

  }, error = function(e) {

    # Si falla la consulta meteorològica principal,
    # no podem completar el registre i retornem NULL.

    return(NULL)
  })
}


# ------------------------------------------------------------
# 3.3. Obtenir les dades ambientals de demà
# ------------------------------------------------------------

# Aquesta funció consulta la previsió horària del dia següent
# i calcula un resum de les condicions ambientals esperades.

fetch_env_tomorrow <- function(lat, lon) {

  tryCatch({

    # Calculem la data de demà per poder seleccionar
    # les hores que corresponen a aquell dia.

    dia_dema <- as.character(TODAY() + 1)


    # Demanem la previsió horària de temperatura i humitat.
    # Es consulten tres dies per assegurar que tenim
    # les dades del dia que ens interessa.

    resposta_meteo <- request(
      "https://api.open-meteo.com/v1/forecast"
    ) |>
      req_url_query(
        latitude = lat,
        longitude = lon,
        hourly = "temperature_2m,relative_humidity_2m",
        forecast_days = 3,
        timezone = "auto"
      ) |>
      req_timeout(8) |>
      req_perform() |>
      resp_body_json()


    # Identifiquem quines observacions corresponen a demà.

    hores_dema <- substr(
      unlist(resposta_meteo$hourly$time),
      1,
      10
    ) == dia_dema


    # Convertim les dades en valors numèrics i seleccionem
    # únicament les hores del dia següent.

    temperatures <- num(
      resposta_meteo$hourly$temperature_2m
    )[hores_dema]

    humitats <- num(
      resposta_meteo$hourly$relative_humidity_2m
    )[hores_dema]


    # També consultem la previsió horària de qualitat de l'aire
    # per obtenir les concentracions de PM2.5.

    resposta_aire <- tryCatch({

      request(
        "https://air-quality-api.open-meteo.com/v1/air-quality"
      ) |>
        req_url_query(
          latitude = lat,
          longitude = lon,
          hourly = "pm2_5",
          forecast_days = 3,
          timezone = "auto"
        ) |>
        req_timeout(8) |>
        req_perform() |>
        resp_body_json()

    }, error = function(e) NULL)


    # Calculem la mitjana de PM2.5 prevista per demà.
    # Si la consulta falla, assignem NA.

    pm25 <- if (is.null(resposta_aire)) {

      NA_real_

    } else {

      hores_aire_dema <- substr(
        unlist(resposta_aire$hourly$time),
        1,
        10
      ) == dia_dema

      mean(
        num(resposta_aire$hourly$pm2_5)[hores_aire_dema],
        na.rm = TRUE
      )
    }


    # Retornem un resum de les condicions previstes:
    # temperatura màxima, humitat mitjana i PM2.5 mitjana.

    list(
      temp = max(temperatures, na.rm = TRUE),
      hum = mean(humitats, na.rm = TRUE),
      pm25 = pm25
    )

  }, error = function(e) {

    # Si hi ha algun problema durant la consulta o el càlcul,
    # retornem NULL.

    return(NULL)
  })
}




# ============================================================
# 4. GESTIÓ I PREVISIÓ DE DESPESES
# ============================================================

# Categories que es poden seleccionar quan un usuari registra
# una despesa relacionada amb la seva situació o tractament.

CATS <- c(
  "Medicació",
  "Visites / proves",
  "Teràpies (fisio, psico…)",
  "Transport",
  "Adaptacions de la llar",
  "Altres"
)


# ------------------------------------------------------------
# 4.1. Calcular una previsió de les despeses d'un usuari
# ------------------------------------------------------------

# Aquesta funció analitza les despeses mensuals i les relaciona
# amb el nivell de malestar registrat per l'usuari.
#
# Si hi ha prou dades, utilitza una regressió lineal per estimar
# les despeses a partir del malestar mitjà mensual.
#
# Si no hi ha prou informació, calcula una mitjana de les
# despeses dels últims mesos.

expense_forecast <- function(uid) {

  # Primer recuperem les despeses de l'usuari.
  # Agrupem els registres per mes i sumem els imports
  # per saber quant ha gastat cada mes.

  despeses <- q(
    "SELECT
substr(data, 1, 7) AS mes,
SUM(quantitat) AS total
FROM expenses
WHERE user_id = ?
  GROUP BY mes
ORDER BY mes",
    uid
  )


  # Si l'usuari encara no ha registrat cap despesa,
  # no podem fer cap previsió.

  if (nrow(despeses) == 0) {
    return(NULL)
  }


  # Ara obtenim el nivell mitjà de malestar de cada mes.
  # Per fer-ho, utilitzem els valors reportats a la taula daily.

  malestar_mensual <- q(
    "SELECT
substr(data, 1, 7) AS mes,
AVG(reportat) AS malestar
FROM daily
WHERE user_id = ?
  GROUP BY mes",
    uid
  )


  # Unim les despeses i el malestar mensual.
  # Només conservem els mesos que tenen informació
  # disponible a les dues taules.

  dades <- inner_join(
    despeses,
    malestar_mensual,
    by = "mes"
  )


  # Si tenim almenys quatre mesos amb dades,
  # podem intentar estimar la relació entre despeses
  # i nivell de malestar mitjançant una regressió lineal.

  if (nrow(dades) >= 4) {

    # Ajustem el model: les despeses totals depenen
    # del malestar mitjà registrat durant cada mes.

    model <- lm(
      total ~ malestar,
      data = dades
    )


    # Utilitzem el malestar de l'últim mes disponible
    # com a referència per calcular la previsió.

    ultim_malestar <- tail(
      dades$malestar,
      1
    )

    previsio <- predict(
      model,
      data.frame(malestar = ultim_malestar)
    )


    # Retornem la despesa estimada i el mètode utilitzat.
    # Evitem que la previsió sigui negativa.

    return(
      list(
        valor = max(0, unname(previsio)),
        metode = paste(
          "Regressió lineal entre la despesa mensual",
          "i el malestar mitjà de l'últim mes."
        )
      )
    )

  } else {

    # Si no tenim quatre mesos amb informació compartida,
    # fem servir una alternativa més senzilla:
    # la mitjana de les despeses dels últims tres mesos
    # disponibles a la base de dades.

    previsio <- mean(
      tail(despeses$total, 3)
    )


    # Retornem el resultat indicant que s'ha utilitzat
# la mitjana dels últims mesos.

return(
  list(
    valor = previsio,
    metode = paste(
      "Mitjana de les despeses dels últims mesos.",
      "Calen almenys quatre mesos amb dades compartides",
      "per utilitzar el model de regressió."
    )
  )
)
}
}





# ============================================================
# 5. GESTIÓ DEL CORREU ELECTRÒNIC I LES CONTRASENYES
# ============================================================


# ------------------------------------------------------------
# 5.1. Crear un hash d'un token
# ------------------------------------------------------------

# Aquesta funció transforma un token en un hash.
# Abans de fer-ho, elimina els espais sobrants i converteix
# totes les lletres a minúscules per mantenir un format uniforme.

hash_tok <- function(tok) {
  
  token_net <- tolower(trimws(tok))
  
  hash_resultat <- hash(
    charToRaw(token_net)
  )
  
  return(bin2hex(hash_resultat))
}


# ------------------------------------------------------------
# 5.2. Enviar correus electrònics
# ------------------------------------------------------------

# Aquesta funció permet enviar correus des de l'aplicació.
# Utilitza el servidor SMTP configurat mitjançant variables
# d'entorn, de manera que les credencials no apareixen al codi.

send_mail <- function(to, subject, body) {
  
  # Llegim l'adreça del servidor SMTP.
  host <- Sys.getenv("MSAPP_SMTP_HOST")
  
  
  # Abans d'enviar el correu, comprovem que tenim configurat
  # el servidor i que el paquet necessari està instal·lat.
  
  if (!nzchar(host) ||
      !requireNamespace("emayili", quietly = TRUE)) {
    
    # Si no podem enviar correus, mostrem el contingut
    # a la consola. Això permet provar l'aplicació
    # sense necessitat de tenir un servidor SMTP configurat.
    
    message(
      "[MODE DESENVOLUPAMENT: SMTP no configurat] ",
      "Correu per a ", to,
      " — ", subject, "\n",
      body
    )
    
    return(invisible(FALSE))
  }
  
  
  # Si la configuració és correcta, preparem i enviem el correu.
  
  tryCatch({
    
    # Creem el missatge amb el destinatari, el remitent
    # i l'assumpte corresponent.
    
    correu <- emayili::envelope(
      to = to,
      from = Sys.getenv("MSAPP_SMTP_FROM"),
      subject = subject
    )
    
    
    # Afegim el contingut del missatge.
    
    correu <- emayili::text(
      correu,
      body
    )
    
    
    # Configurem la connexió amb el servidor de correu.
    # El port 587 és el valor utilitzat per defecte.
    
    servidor <- emayili::server(
      host = host,
      port = as.integer(Sys.getenv("MSAPP_SMTP_PORT", "587")),
      username = Sys.getenv("MSAPP_SMTP_USER"),
      password = Sys.getenv("MSAPP_SMTP_PASS")
    )
    
    
    # Enviem el correu electrònic.
    
    servidor(correu, verbose = FALSE)
    
    return(invisible(TRUE))
    
    
  }, error = function(e) {
    
    # Si es produeix algun error durant l'enviament,
    # mostrem el motiu a la consola i indiquem que
    # el correu no s'ha pogut enviar.
    
    message(
      "Error enviant correu: ",
      conditionMessage(e)
    )
    
    return(invisible(FALSE))
  })
}


# ------------------------------------------------------------
# 5.3. Comprovar si una adreça de correu és vàlida
# ------------------------------------------------------------

# Aquesta funció comprova que el correu tingui una estructura
# bàsica correcta: un nom, una arrova, un domini i una extensió.

valid_email <- function(x) {
  
  grepl(
    "^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$",
    x
  )
}


# ------------------------------------------------------------
# 5.4. Obtenir la llista de professionals sanitaris
# ------------------------------------------------------------

# Aquesta funció consulta la base de dades i recupera
# els usuaris que tenen el rol de sanitari i que han
# acceptat els termes i condicions.
#
# El resultat es prepara en un format que es pot utilitzar
# directament en un menú desplegable de l'aplicació.

san_choices <- function() {
  
  # Recuperem les dades dels professionals sanitaris.
  # Els ordenem alfabèticament segons el seu nom.
  
  sanitaris <- q(
    "SELECT id, nom, username
     FROM users
     WHERE role = 'sanitari'
       AND terms_at IS NOT NULL
     ORDER BY nom"
  )
  
  
  # Preparem el text que apareixerà al menú.
  # Si el professional no té nom registrat, mostrem
  # directament el seu nom d'usuari.
  # Si té nom, també hi afegim el username entre parèntesis.
  
  etiquetes <- ifelse(
    is.na(sanitaris$nom) | sanitaris$nom == "",
    sanitaris$username,
    paste0(
      sanitaris$nom,
      " (",
      sanitaris$username,
      ")"
    )
  )
  
  
  # Creem les opcions del menú desplegable.
  # Cada professional queda identificat pel seu ID.
  # També afegim una primera opció per deixar el pacient
  # sense cap professional sanitari assignat.
  
  opcions <- c(
    "— Cap sanitari assignat —" = "",
    setNames(sanitaris$id, etiquetes)
  )
  
  return(opcions)
}




# ---------- 6. Termes i condicions (prototip) -----------------------

terms_modal <- function(role) {
  
  modalDialog(
    title = "Termes i condicions (prototip)",
    easyClose = FALSE,
    size = "l",
    
    # Avís sobre l'ús de l'aplicació
    p(
      "Aquesta aplicació és un prototip d'investigació/docència. ",
      strong("No és un producte sanitari"),
      " ni substitueix el criteri del teu equip mèdic."
    ),
    
    # Informació sobre privacitat i tractament de dades
    tags$ul(
      tags$li(
        "Les dades de salut són dades de categoria especial ",
        "(RGPD, art. 9) i només es tracten amb el teu consentiment explícit."
      ),
      
      tags$li(
        "Un sanitari només pot veure les dades dels pacients ",
        "que l'han triat com a sanitari de referència."
      ),
      
      tags$li(
        "Els investigadors només accedeixen a dades pseudonimitzades ",
        "dels pacients que han acceptat compartir-les."
      ),
      
      tags$li(
        "Pots exportar o esborrar les teves dades en qualsevol moment ",
        "(funcionalitat pendent d'implementar)."
      )
    ),
    
    # Acceptació obligatòria dels termes
    checkboxInput(
      inputId = "acc_terms",
      label = "He llegit i accepto els termes i condicions",
      value = FALSE
    ),
    
    # Compartició opcional de dades per als pacients
    if (role == "pacient") {
      checkboxInput(
        inputId = "acc_share",
        label = paste(
          "(Opcional) Accepto compartir estadístiques pseudonimitzades",
          "per millorar el model general d'altres usuaris i per a recerca"
        ),
        value = FALSE
      )
    },
    
    # Botó per continuar
    footer = actionButton(
      inputId = "terms_ok",
      label = "Continua",
      class = "btn-primary"
    )
  )
}



# ---------- 7. UI ---------------------------------------------------
auth_ui <- card(
  card_header("MS Companion"),
  navset_tab(
    nav_panel("Inici de sessió",
              textInput("li_user", "Usuari o correu"), passwordInput("li_pw", "Contrasenya"),
              actionButton("li_go", "Entra", class = "btn-primary")),
    nav_panel("Registre",
              radioButtons("rg_role", "Sóc…", c("Pacient" = "pacient", "Sanitari" = "sanitari",
                                                "Investigador" = "investigador"), inline = TRUE),
              textInput("rg_nom", "Nom i cognoms"),
              textInput("rg_user", "Nom d'usuari"),
              textInput("rg_email", "Correu electrònic"),
              passwordInput("rg_pw", "Contrasenya (mín. 8 caràcters)"),
              passwordInput("rg_pw2", "Repeteix la contrasenya"),
              conditionalPanel("input.rg_role == 'sanitari'",
                               textInput("rg_colegiat", "Número de col·legiat")),
              conditionalPanel("input.rg_role == 'investigador'",
                               passwordInput("rg_code", "Codi d'accés d'investigador")),
              actionButton("rg_go", "Crea el compte", class = "btn-primary")),
    nav_panel("He oblidat la contrasenya",
              p("1. Indica el teu correu i t'enviarem un codi (caduca en 30 minuts)."),
              textInput("fp_email", "Correu electrònic"),
              actionButton("fp_send", "Envia el codi"),
              hr(),
              p("2. Introdueix el codi rebut i la nova contrasenya."),
              textInput("fp_code", "Codi"),
              passwordInput("fp_pw", "Nova contrasenya (mín. 8 caràcters)"),
              actionButton("fp_reset", "Canvia la contrasenya", class = "btn-primary"))))

stats_panels <- function() tagList(
  uiOutput("kpis"),
  layout_columns(col_widths = c(7, 5),
                 card(card_header("Malestar: reportat vs previst"), plotOutput("p_time", height = 280)),
                 card(card_header("Què t'influeix més"), plotOutput("p_drivers", height = 280))),
  card(card_header("Resum en llenguatge planer"), uiOutput("plain")),
  card(card_header("Exactitud de les prediccions de demà"), uiOutput("calib_txt")),
  card(card_header("Despeses mensuals"), plotOutput("p_exp", height = 250)),
  card(card_header("Últims registres"), DTOutput("t_daily")))

infeccions_ui <- function(id_prefix = "") tagList(
  checkboxGroupInput("infeccions", "Malaltia recent (pots marcar-ne diverses)",
                     c("Refredat" = "Refredat", "Febre" = "Febre", "Infecció (p.ex. urinària)" = "Infeccio")),
  conditionalPanel("input.infeccions && input.infeccions.indexOf('Refredat') > -1",
                   radioButtons("sev_refredat", "Intensitat del refredat",
                                c("Lleu" = 1, "Moderat" = 2, "Greu" = 3), inline = TRUE)),
  conditionalPanel("input.infeccions && input.infeccions.indexOf('Febre') > -1",
                   numericInput("febre_temp", "Temperatura màxima (°C)", 38, 36, 42, 0.1)),
  conditionalPanel("input.infeccions && input.infeccions.indexOf('Infeccio') > -1",
                   radioButtons("sev_infeccio", "Intensitat de la infecció",
                                c("Lleu" = 1, "Moderat" = 2, "Greu" = 3), inline = TRUE)))

main_ui <- function(role) {
  head <- div(class = "d-flex justify-content-between align-items-center mb-2",
              strong(textOutput("whoami", inline = TRUE)),
              actionButton("logout", "Surt", class = "btn-sm btn-outline-secondary"))
  if (role == "sanitari") {
    tagList(head, selectInput("pat_sel", "Pacient", choices = NULL),
            navset_card_tab(
              nav_panel("Estadístiques", stats_panels()),
              nav_panel("Comentaris clínics",
                        layout_columns(col_widths = c(5, 7),
                                       card(textAreaInput("note_txt", "Nou comentari", rows = 5, width = "100%"),
                                            checkboxInput("note_vis", "Visible per al pacient", TRUE),
                                            actionButton("note_add", "Desa el comentari", class = "btn-primary")),
                                       card(DTOutput("t_notes"))))))
  } else if (role == "investigador") {
    tagList(head, navset_card_tab(
      nav_panel("Dataset",
                layout_columns(col_widths = c(4, 4, 4),
                               selectizeInput("rs_sexe", "Sexe biològic", NULL, multiple = TRUE),
                               selectizeInput("rs_em", "Tipus d'EM", NULL, multiple = TRUE),
                               div(br(), downloadButton("dl_csv", "Descarrega CSV"))),
                uiOutput("rs_kpis"), DTOutput("rs_table")),
      nav_panel("Gràfics",
                selectInput("rs_plot", "Gràfic", c(
                  "Malestar per sexe biològic" = "sexe", "Malestar vs temperatura" = "temp",
                  "Malestar vs hores de son" = "son", "Malestar per tipus d'EM" = "em",
                  "Previst vs reportat (calibratge)" = "calib", "Matriu de correlacions" = "cor")),
                plotOutput("rs_plot_out", height = 450)),
      nav_panel("Anàlisi",
                selectizeInput("rs_pred", "Variables explicatives (resposta: malestar reportat)",
                               c("son", "estres", "activitat", "cigarretes", "refredat", "febre_graus", "infeccio",
                                 "canvi_loc", "temp", "humitat", "pm25", "sexe", "tipus_em"),
                               selected = c("son", "estres", "temp"), multiple = TRUE),
                p(em("Si hi ha lme4 instal·lat s'ajusta un model mixt amb intercepció aleatòria per pacient; ",
                     "si no, una regressió lineal (sense tenir en compte mesures repetides).")),
                verbatimTextOutput("rs_method"), DTOutput("rs_coefs"))))
  } else {
    tagList(head, navset_card_tab(
      nav_panel("Avui",
                uiOutput("survey_ui"),
                layout_columns(col_widths = c(6, 6),
                               card(card_header("Formulari diari"),
                                    sliderInput("son", "Hores de son", 0, 12, 7, step = 0.5),
                                    sliderInput("estres", "Estrès (0-10)", 0, 10, 4),
                                    numericInput("activitat", "Activitat física (min)", 30, 0, 300),
                                    numericInput("cigarretes", "Cigarretes fumades avui (0 si cap)", 0, 0, 80),
                                    infeccions_ui(),
                                    checkboxInput("canvi_loc", "Canvi de localitat (temporal o permanent)")),
                               card(card_header("Predicció instantània"), uiOutput("pred_box"),
                                    hr(),
                                    sliderInput("reportat", "Com et sents realment? (0 = molt bé, 10 = molt malament)", 0, 10, 4, step = 0.5),
                                    actionButton("save_daily", "Desa el registre d'avui i personalitza el model", class = "btn-primary")))),
      nav_panel("Demà",
                layout_columns(col_widths = c(6, 6),
                               card(card_header("Com preveus que serà demà?"),
                                    sliderInput("son_d", "Hores de son previstes", 0, 12, 7, step = 0.5),
                                    sliderInput("estres_d", "Estrès esperat (0-10)", 0, 10, 4),
                                    numericInput("act_d", "Activitat prevista (min)", 30, 0, 300),
                                    numericInput("cig_d", "Cigarretes previstes", 0, 0, 80),
                                    checkboxInput("cont_malalt", "Espero seguir malalt (usa la malaltia marcada a «Avui»)"),
                                    checkboxInput("canvi_d", "Canvi de localitat demà"),
                                    actionButton("get_env_d", "Obté la previsió meteo de demà"),
                                    layout_columns(numericInput("temp_d", "Temp. màx. (°C)", 22), numericInput("hum_d", "Humitat (%)", 50),
                                                   numericInput("pm_d", "PM2.5 (µg/m³)", 10))),
                               card(card_header("Predicció per a demà"), uiOutput("fc_box"),
                                    actionButton("save_fc", "Desa la predicció (després te'n preguntarem l'exactitud)",
                                                 class = "btn-primary")))),
      nav_panel("Ambient",
                card(p("Factors ambientals del moment (Open-Meteo, segons la localitat del perfil)."),
                     actionButton("get_env", "Obté ambient actual"),
                     layout_columns(numericInput("temp_in", "Temperatura (°C)", 20),
                                    numericInput("hum_in", "Humitat (%)", 50),
                                    numericInput("pres_in", "Pressió (hPa)", 1013),
                                    numericInput("pm_in", "PM2.5 (µg/m³)", 10)))),
      nav_panel("Perfil inicial",
                card(layout_columns(col_widths = c(4, 4, 4),
                                    numericInput("altura", "Altura (cm)", NA), numericInput("edat", "Edat", NA),
                                    selectInput("sexe", "Sexe biològic", c("Femení", "Masculí", "Intersex / altre")),
                                    numericInput("pes", "Pes (kg)", NA), textInput("localitat", "Localitat"),
                                    selectInput("tipus_em", "Tipus d'EM", c("Desconegut", "EMRR", "EMPS", "EMPP")),
                                    numericInput("anys_dx", "Anys des del diagnòstic", NA),
                                    selectInput("genetica", "Predisposició genètica (p.ex. HLA-DRB1*15:01)", c("Desconeguda", "Sí", "No")),
                                    checkboxInput("sens_calor", "Empitjoro amb la calor", TRUE),
                                    selectInput("sanitari_id", "El meu sanitari (compartiràs les teves dades amb ell/a)", choices = NULL)),
                     textAreaInput("antecedents", "Antecedents mèdics", rows = 3),
                     actionButton("save_profile", "Desa el perfil", class = "btn-primary"))),
      nav_panel("Despeses",
                layout_columns(col_widths = c(4, 8),
                               card(dateInput("e_data", "Data", TODAY()), selectInput("e_cat", "Categoria", CATS),
                                    numericInput("e_q", "Import (€)", 0, 0), textInput("e_nota", "Nota"),
                                    actionButton("e_add", "Afegeix", class = "btn-primary")),
                               card(uiOutput("e_forecast"), DTOutput("t_exp")))),
      nav_panel("Estadístiques", stats_panels()),
      nav_panel("Comentaris del sanitari", card(DTOutput("t_my_notes")))))
  }
}

ui <- page_fluid(theme = bs_theme(version = 5, preset = "flatly"),
                 titlePanel("MS Companion"), uiOutput("root"))

# ---------- 8. Servidor ---------------------------------------------
server <- function(input, output, session) {
  rv <- reactiveValues(user = NULL, tick = 0)
  note <- function(...) showNotification(..., session = session)
  
  output$root   <- renderUI(if (is.null(rv$user)) auth_ui else main_ui(rv$user$role))
  output$whoami <- renderText(paste0(rv$user$nom %||% rv$user$username, " (", rv$user$role, ")"))
  
  # ---- registre / login / recuperació / termes
  start_session <- function(row) {
    rv$user <- as.list(row[, c("id", "username", "nom", "role", "terms_at")])
    if (is.na(row$terms_at)) showModal(terms_modal(row$role))
  }
  observeEvent(input$rg_go, {
    u <- trimws(input$rg_user); em <- tolower(trimws(input$rg_email)); nom <- trimws(input$rg_nom)
    role <- input$rg_role
    if (!nzchar(nom)) return(note("Indica el teu nom.", type = "error"))
    if (nchar(u) < 3 || !grepl("^[A-Za-z0-9_.-]+$", u))
      return(note("Usuari: ≥3 caràcters (lletres, números, . _ -).", type = "error"))
    if (!valid_email(em)) return(note("Correu electrònic no vàlid.", type = "error"))
    if (nchar(input$rg_pw) < 8) return(note("La contrasenya ha de tenir ≥8 caràcters.", type = "error"))
    if (!identical(input$rg_pw, input$rg_pw2)) return(note("Les contrasenyes no coincideixen.", type = "error"))
    if (role == "sanitari" && !nzchar(trimws(input$rg_colegiat %||% "")))
      return(note("Indica el número de col·legiat.", type = "error"))
    if (role == "investigador") {
      code <- Sys.getenv("MSAPP_RESEARCHER_CODE")
      if (!nzchar(code) || !identical(input$rg_code, code))
        return(note("Codi d'investigador incorrecte o registre d'investigadors tancat.", type = "error"))
    }
    if (nrow(q("SELECT 1 FROM users WHERE username = ? OR email = ?", u, em)) > 0)
      return(note("Aquest usuari o correu ja existeix.", type = "error"))
    ex("INSERT INTO users (username, email, nom, pw, role, colegiat) VALUES (?,?,?,?,?,?)",
       u, em, nom, password_store(input$rg_pw), role, trimws(input$rg_colegiat %||% ""))
    start_session(q("SELECT * FROM users WHERE username = ?", u))
  })
  observeEvent(input$li_go, {
    id <- trimws(input$li_user)
    r <- q("SELECT * FROM users WHERE username = ? OR email = ?", id, tolower(id))
    if (nrow(r) == 1 && password_verify(r$pw, input$li_pw)) start_session(r)
    else note("Usuari o contrasenya incorrectes.", type = "error")
  })
  observeEvent(input$fp_send, {
    em <- tolower(trimws(input$fp_email))
    r <- if (valid_email(em)) q("SELECT id FROM users WHERE email = ?", em) else data.frame()
    if (nrow(r) == 1) {
      tok <- bin2hex(random(4))
      ex("UPDATE users SET reset_hash = ?, reset_expires = ?, reset_tries = 0 WHERE id = ?",
         hash_tok(tok), as.numeric(Sys.time()) + 1800, r$id)
      send_mail(em, "MS Companion: codi per recuperar la contrasenya",
                paste0("El teu codi és: ", tok, "\nCaduca en 30 minuts. Si no l'has demanat tu, ignora aquest correu."))
    }
    note("Si el correu existeix, t'hem enviat un codi (caduca en 30 minuts).")   # mateixa resposta sempre
  })
  observeEvent(input$fp_reset, {
    em <- tolower(trimws(input$fp_email))
    r <- q("SELECT id, reset_hash, reset_expires, reset_tries FROM users WHERE email = ?", em)
    has_tok <- nrow(r) == 1 && !is.na(r$reset_hash)
    ok <- has_tok && r$reset_expires > as.numeric(Sys.time()) && r$reset_tries < 5
    if (has_tok) ex("UPDATE users SET reset_tries = reset_tries + 1 WHERE id = ?", r$id)
    if (!(ok && identical(hash_tok(input$fp_code), r$reset_hash)))
      return(note("Codi incorrecte o caducat.", type = "error"))
    if (nchar(input$fp_pw) < 8) return(note("La contrasenya ha de tenir ≥8 caràcters.", type = "error"))
    ex("UPDATE users SET pw = ?, reset_hash = NULL, reset_expires = NULL, reset_tries = 0 WHERE id = ?",
       password_store(input$fp_pw), r$id)
    note("Contrasenya canviada. Ja pots iniciar sessió.")
  })
  observeEvent(input$terms_ok, {
    if (!isTRUE(input$acc_terms)) return(note("Cal acceptar els termes per continuar.", type = "warning"))
    ex("UPDATE users SET terms_at = ?, share_stats = ? WHERE id = ?",
       as.character(Sys.time()),
       as.integer(rv$user$role == "pacient" && isTRUE(input$acc_share)), rv$user$id)
    rv$user$terms_at <- as.character(Sys.time()); removeModal()
  })
  observeEvent(input$logout, { rv$user <- NULL })
  
  # ---- pacient objectiu (el propi, o un dels assignats al sanitari)
  observe({
    req(rv$user, rv$user$role == "sanitari"); rv$tick
    p <- q("SELECT u.id, u.username, u.nom FROM users u JOIN profile p ON p.user_id = u.id
            WHERE p.sanitari_id = ? AND u.terms_at IS NOT NULL", rv$user$id)
    updateSelectInput(session, "pat_sel", choices = setNames(p$id, ifelse(is.na(p$nom) | p$nom == "", p$username, p$nom)),
                      selected = isolate(input$pat_sel))   # no perdre el pacient seleccionat
  })
  target <- reactive({
    req(rv$user)
    if (rv$user$role == "sanitari") {
      req(input$pat_sel)
      ok <- q("SELECT 1 FROM profile WHERE user_id = ? AND sanitari_id = ?",
              as.integer(input$pat_sel), rv$user$id)
      req(nrow(ok) == 1)                       # un sanitari només pot veure els seus pacients
      as.integer(input$pat_sel)
    } else rv$user$id
  })
  model_r <- reactive({ rv$tick; get_model(as.integer(target())) })
  
  # ---- perfil
  load_profile <- function() isolate({
    if (is.null(rv$user) || rv$user$role != "pacient") return(invisible(NULL))
    p <- q("SELECT * FROM profile WHERE user_id = ?", rv$user$id)
    updateSelectInput(session, "sanitari_id", choices = san_choices(),
                      selected = if (nrow(p) == 1) as.character(p$sanitari_id %||% "") else "")
    if (nrow(p) == 1) {
      updateNumericInput(session, "altura", value = p$altura)
      updateNumericInput(session, "edat", value = p$edat)
      updateSelectInput(session, "sexe", selected = p$sexe)
      updateNumericInput(session, "pes", value = p$pes)
      updateTextInput(session, "localitat", value = p$localitat)
      updateSelectInput(session, "tipus_em", selected = p$tipus_em)
      updateNumericInput(session, "anys_dx", value = p$anys_dx)
      updateSelectInput(session, "genetica", selected = p$genetica)
      updateCheckboxInput(session, "sens_calor", value = as.logical(p$sens_calor))
      updateTextAreaInput(session, "antecedents", value = p$antecedents)
    }
  })
  # s'executa després que el formulari s'hagi dibuixat, perquè els updates arribin a inputs existents
  observeEvent(rv$user$id, {
    if (identical(rv$user$role, "pacient")) session$onFlushed(load_profile, once = TRUE)
  })
  observeEvent(input$save_profile, {
    g <- if (nzchar(input$localitat)) geocode(input$localitat) else NULL
    ex("INSERT INTO profile (user_id, altura, edat, sexe, pes, localitat, lat, lon, tipus_em, anys_dx,
                             antecedents, genetica, sens_calor, sanitari_id)
        VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?)
        ON CONFLICT (user_id) DO UPDATE SET altura = EXCLUDED.altura, edat = EXCLUDED.edat,
          sexe = EXCLUDED.sexe, pes = EXCLUDED.pes, localitat = EXCLUDED.localitat,
          lat = EXCLUDED.lat, lon = EXCLUDED.lon, tipus_em = EXCLUDED.tipus_em,
          anys_dx = EXCLUDED.anys_dx, antecedents = EXCLUDED.antecedents,
          genetica = EXCLUDED.genetica, sens_calor = EXCLUDED.sens_calor,
          sanitari_id = EXCLUDED.sanitari_id",
       rv$user$id, input$altura, as.integer(input$edat), input$sexe, input$pes, input$localitat,
       g$lat %||% NA_real_, g$lon %||% NA_real_, input$tipus_em, as.integer(input$anys_dx),
       input$antecedents, input$genetica, as.integer(input$sens_calor),
       as.integer(input$sanitari_id))
    rv$tick <- rv$tick + 1
    note(if (is.null(g) && nzchar(input$localitat))
      "Perfil desat (no s'ha pogut geolocalitzar la localitat)." else "Perfil desat.")
  })
  sens_calor <- reactive({ rv$tick; v <- q("SELECT sens_calor FROM profile WHERE user_id = ?", rv$user$id)$sens_calor
  if (length(v)) v else 0 })
  user_loc <- function() q("SELECT lat, lon FROM profile WHERE user_id = ?", rv$user$id)
  
  # ---- ambient
  observeEvent(input$get_env, {
    p <- user_loc()
    if (nrow(p) == 0 || is.na(p$lat)) return(note("Desa primer el perfil amb una localitat vàlida.", type = "warning"))
    e <- fetch_env(p$lat, p$lon)
    if (is.null(e)) return(note("No s'ha pogut obtenir el temps.", type = "error"))
    updateNumericInput(session, "temp_in", value = e$temp)
    updateNumericInput(session, "hum_in", value = e$hum)
    updateNumericInput(session, "pres_in", value = e$pres)
    if (!is.na(e$pm25)) updateNumericInput(session, "pm_in", value = e$pm25)
  })
  observeEvent(input$get_env_d, {
    p <- user_loc()
    if (nrow(p) == 0 || is.na(p$lat)) return(note("Desa primer el perfil amb una localitat vàlida.", type = "warning"))
    e <- fetch_env_tomorrow(p$lat, p$lon)
    if (is.null(e)) return(note("No s'ha pogut obtenir la previsió.", type = "error"))
    updateNumericInput(session, "temp_d", value = round(e$temp, 1))
    updateNumericInput(session, "hum_d", value = round(e$hum))
    if (!is.na(e$pm25)) updateNumericInput(session, "pm_d", value = round(e$pm25, 1))
  })
  
  # ---- predicció instantània (avui)
  cur_x <- reactive({
    req(rv$user, input$son, input$estres)
    iv <- inf_vals(input$infeccions, input$sev_refredat, input$febre_temp, input$sev_infeccio)
    make_x(input$son, input$estres, input$activitat %||% 30, input$cigarretes %||% 0,
           iv$refredat, iv$febre, iv$infeccio, isTRUE(input$canvi_loc),
           input$temp_in %||% 20, input$hum_in %||% 50, input$pm_in %||% 10, sens_calor())
  })
  output$pred_box <- renderUI({
    pr <- predict_mod(model_r(), cur_x())
    col <- if (pr$mu < 3.5) "#2e8b57" else if (pr$mu < 6.5) "#e0a800" else "#c0392b"
    lab <- if (pr$mu < 3.5) "Dia previsiblement bo" else if (pr$mu < 6.5) "Malestar moderat" else "Malestar alt"
    tagList(
      div(style = sprintf("font-size:3rem;font-weight:700;color:%s", col), sprintf("%.1f / 10", pr$mu)),
      p(lab, sprintf("(interval ~ ±%.1f)", 1.28 * pr$sd)),
      span(class = "badge text-bg-secondary",
           if (model_r()$n == 0) "Model inicial per defecte" else sprintf("Model personalitzat (%d registres)", model_r()$n)),
      p(class = "text-muted small mt-2",
        "Model inicial amb coeficients orientatius, pendents d'ancorar amb dades obertes (BRAINTEASER, mSense)."))
  })
  
  # ---- enquesta d'exactitud (si ahir vam fer una predicció per a avui)
  output$survey_ui <- renderUI({
    rv$tick; req(rv$user)
    f <- q("SELECT pred_cal, sd FROM forecasts WHERE user_id = ? AND target_date = ? AND rating IS NULL",
           rv$user$id, as.character(TODAY()))
    if (nrow(f) == 0) return(NULL)
    card(card_header("Enquesta d'exactitud"),
         p(sprintf("Ahir et vam preveure un malestar de %.1f/10 per a avui. Quan hagis registrat com et sents, digue'ns com d'encertada ha estat:", f$pred_cal)),
         layout_columns(
           radioButtons("sv_rating", "Exactitud", c("1 · gens" = 1, "2" = 2, "3" = 3, "4" = 4, "5 · molt" = 5),
                        inline = TRUE, selected = character(0)),
           radioButtons("sv_dir", "La predicció era…", c("Massa baixa" = -1, "Correcta" = 0, "Massa alta" = 1),
                        inline = TRUE, selected = character(0))))
  })
  
  observeEvent(input$save_daily, {
    uid <- rv$user$id; d <- as.character(TODAY()); x <- cur_x()
    iv <- inf_vals(input$infeccions, input$sev_refredat, input$febre_temp, input$sev_infeccio)
    existed <- nrow(q("SELECT 1 FROM daily WHERE user_id = ? AND data = ?", uid, d)) > 0
    pr <- predict_mod(get_model(uid), x)$mu
    ex("INSERT INTO daily (user_id,data,son,estres,activitat,cigarretes,refredat,febre_temp,
        infeccio,canvi_loc,temp,humitat,pm25,pred,reportat) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)
        ON CONFLICT (user_id, data) DO UPDATE SET son = EXCLUDED.son, estres = EXCLUDED.estres,
          activitat = EXCLUDED.activitat, cigarretes = EXCLUDED.cigarretes, refredat = EXCLUDED.refredat,
          febre_temp = EXCLUDED.febre_temp, infeccio = EXCLUDED.infeccio, canvi_loc = EXCLUDED.canvi_loc,
          temp = EXCLUDED.temp, humitat = EXCLUDED.humitat, pm25 = EXCLUDED.pm25,
          pred = EXCLUDED.pred, reportat = EXCLUDED.reportat",
       uid, d, input$son, input$estres, input$activitat %||% 30, input$cigarretes %||% 0,
       as.integer(iv$refredat), iv$febre, as.integer(iv$infeccio), as.integer(isTRUE(input$canvi_loc)),
       input$temp_in %||% 20, input$hum_in %||% 50, input$pm_in %||% 10, pr, input$reportat)
    if (!existed) update_model(uid, x, input$reportat)       # no comptem dues vegades el mateix dia
    ex("UPDATE forecasts SET reportat = ?, rating = COALESCE(?, rating), direccio = COALESCE(?, direccio)
        WHERE user_id = ? AND target_date = ?", input$reportat,
       if (length(input$sv_rating)) as.integer(input$sv_rating) else NA_integer_,
       if (length(input$sv_dir)) as.integer(input$sv_dir) else NA_integer_, uid, d)
    rv$tick <- rv$tick + 1
    note("Registre desat. El model s'ha actualitzat.")
  })
  
  # ---- predicció per a demà
  x_tomorrow <- reactive({
    req(rv$user, input$son_d, input$estres_d)
    iv <- if (isTRUE(input$cont_malalt)) inf_vals(input$infeccions, input$sev_refredat, input$febre_temp, input$sev_infeccio)
    else list(refredat = 0, febre = NA_real_, infeccio = 0)
    make_x(input$son_d, input$estres_d, input$act_d %||% 30, input$cig_d %||% 0,
           iv$refredat, iv$febre, iv$infeccio, isTRUE(input$canvi_d),
           input$temp_d %||% 20, input$hum_d %||% 50, input$pm_d %||% 10, sens_calor())
  })
  fc <- reactive({ rv$tick; forecast_for(rv$user$id, x_tomorrow()) })
  output$fc_box <- renderUI({
    f <- fc()
    col <- if (f$mu < 3.5) "#2e8b57" else if (f$mu < 6.5) "#e0a800" else "#c0392b"
    tagList(
      p(strong(format(TODAY() + 1, "%d/%m/%Y"))),
      div(style = sprintf("font-size:3rem;font-weight:700;color:%s", col), sprintf("%.1f / 10", f$mu)),
      p(sprintf("interval ~ %.1f – %.1f", max(0, f$mu - 1.28 * f$sd), min(10, f$mu + 1.28 * f$sd))),
      if (f$ci$n > 0) p(class = "text-muted small",
                        sprintf("Calibrada amb %d prediccions anteriors (correcció %+.2f punts).", f$ci$n, f$ci$bias))
      else p(class = "text-muted small", "Encara sense calibratge: respon l'enquesta d'exactitud els dies vinents."))
  })
  observeEvent(input$save_fc, {
    f <- fc()
    ex("INSERT INTO forecasts (user_id, target_date, pred_raw, pred_cal, sd) VALUES (?,?,?,?,?)
        ON CONFLICT (user_id, target_date) DO UPDATE SET pred_raw = EXCLUDED.pred_raw,
          pred_cal = EXCLUDED.pred_cal, sd = EXCLUDED.sd,
          reportat = NULL, rating = NULL, direccio = NULL",
       rv$user$id, as.character(TODAY() + 1), f$raw, f$mu, f$sd)
    note("Predicció desada. Demà et preguntarem com d'encertada ha estat.")
  })
  
  # ---- despeses
  exp_r <- reactive({ rv$tick; q("SELECT data, categoria, quantitat, nota FROM expenses WHERE user_id = ? ORDER BY data DESC", as.integer(target())) })
  observeEvent(input$e_add, {
    req(input$e_q > 0)
    ex("INSERT INTO expenses (user_id, data, categoria, quantitat, nota) VALUES (?,?,?,?,?)",
       rv$user$id, as.character(input$e_data), input$e_cat, input$e_q, input$e_nota)
    rv$tick <- rv$tick + 1
  })
  output$t_exp <- renderDT(datatable(exp_r(), rownames = FALSE, options = list(pageLength = 6)))
  output$e_forecast <- renderUI({
    rv$tick; f <- expense_forecast(rv$user$id)
    if (is.null(f)) p("Encara no hi ha despeses registrades.")
    else tagList(h4(sprintf("Despesa prevista el mes vinent: %.0f €", f$valor)), em(f$metode))
  })
  
  # ---- comentaris clínics
  observeEvent(input$note_add, {
    pid <- target(); req(nzchar(trimws(input$note_txt)))
    ex("INSERT INTO notes (patient_id, author_id, data, text, visible) VALUES (?,?,?,?,?)",
       pid, rv$user$id, as.character(Sys.time()), trimws(input$note_txt), as.integer(isTRUE(input$note_vis)))
    updateTextAreaInput(session, "note_txt", value = ""); rv$tick <- rv$tick + 1
  })
  output$t_notes <- renderDT({
    rv$tick
    datatable(q("SELECT n.data, u.nom AS autor, n.text AS comentari,
                        CASE n.visible WHEN 1 THEN 'sí' ELSE 'no' END AS visible_pacient
                 FROM notes n JOIN users u ON u.id = n.author_id
                 WHERE n.patient_id = ? ORDER BY n.data DESC", target()),
              rownames = FALSE, options = list(pageLength = 6))
  })
  output$t_my_notes <- renderDT({
    rv$tick
    datatable(q("SELECT n.data, u.nom AS sanitari, n.text AS comentari
                 FROM notes n JOIN users u ON u.id = n.author_id
                 WHERE n.patient_id = ? AND n.visible = 1 ORDER BY n.data DESC", rv$user$id),
              rownames = FALSE, options = list(pageLength = 6))
  })
  
  # ---- estadístiques (pacient / sanitari)
  daily_r <- reactive({
    rv$tick
    q("SELECT * FROM daily WHERE user_id = ? ORDER BY data", as.integer(target())) |>
      mutate(data = as.Date(data))
  })
  output$kpis <- renderUI({
    d <- daily_r(); if (nrow(d) == 0) return(p("Encara no hi ha registres."))
    tend <- if (nrow(d) >= 5) coef(lm(reportat ~ as.numeric(data), d))[2] * 30 else NA
    layout_columns(
      value_box("Malestar mitjà", sprintf("%.1f", mean(d$reportat)), theme = "primary"),
      value_box("Dies amb malestar ≥ 7", sprintf("%.0f %%", 100 * mean(d$reportat >= 7)), theme = "danger"),
      value_box("Tendència (per mes)", if (is.na(tend)) "—" else sprintf("%+.1f", tend), theme = "secondary"),
      value_box("Registres", nrow(d), theme = "info"))
  })
  output$p_time <- renderPlot({
    d <- daily_r(); validate(need(nrow(d) >= 2, "Calen almenys 2 registres."))
    ggplot(d, aes(data)) + geom_line(aes(y = reportat, colour = "Reportat"), linewidth = 1) +
      geom_line(aes(y = pred, colour = "Previst"), linetype = "dashed") +
      labs(x = NULL, y = "Malestar (0-10)", colour = NULL) + theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })
  output$p_drivers <- renderPlot({
    m <- model_r()$m[-1]
    df <- data.frame(f = FEATS[-1], Personalitzat = m, Defecte = BETA0[-1]) |> pivot_longer(-f)
    ggplot(df, aes(reorder(f, value), value, fill = name)) +
      geom_col(position = "dodge") + coord_flip() +
      labs(x = NULL, y = "Efecte sobre el malestar (punts per unitat)", fill = NULL) +
      theme_minimal(base_size = 12) + theme(legend.position = "bottom")
  })
  output$plain <- renderUI({
    m <- model_r()$m[-1]; names(m) <- FEATS[-1]
    up <- names(sort(m, decreasing = TRUE))[1:2]; dn <- names(sort(m))[1:2]
    tagList(
      p(strong("Factors que més fan empitjorar: "), paste(up, collapse = " i "), "."),
      p(strong("Factors que més ajuden: "), paste(dn, collapse = " i "), "."),
      em("Són associacions estimades amb les dades, no relacions causals."))
  })
  output$calib_txt <- renderUI({
    rv$tick; ci <- calib_info(as.integer(target()))
    if (ci$n == 0) return(p("Encara no hi ha prediccions de demà avaluades."))
    p(sprintf("Prediccions avaluades: %d · error absolut mitjà: %.1f punts · biaix corregit: %+.2f · exactitud percebuda per l'usuari: %s",
              ci$n, ci$mae, ci$bias, if (is.na(ci$rating)) "—" else sprintf("%.1f/5", ci$rating)))
  })
  output$p_exp <- renderPlot({
    e <- exp_r(); validate(need(nrow(e) > 0, "Sense despeses registrades."))
    e |> mutate(mes = substr(data, 1, 7)) |>
      ggplot(aes(mes, quantitat, fill = categoria)) + geom_col() +
      labs(x = NULL, y = "€", fill = NULL) + theme_minimal(base_size = 12)
  })
  output$t_daily <- renderDT({
    d <- daily_r() |> arrange(desc(data)) |> head(30) |>
      select(data, son, estres, activitat, cigarretes, temp, humitat, pm25, pred, reportat)
    datatable(d, rownames = FALSE, options = list(pageLength = 7)) |> formatRound(c("pred", "reportat"), 1)
  })
  
  # ---- investigadors: dataset pseudonimitzat (només pacients que han acceptat compartir)
  is_res <- function() req(rv$user, rv$user$role == "investigador")
  rs_all <- reactive({
    is_res(); rv$tick
    d <- q("SELECT u.id AS uid, p.sexe, p.edat, p.altura, p.pes, p.tipus_em, p.anys_dx, p.genetica,
                   d.data, d.son, d.estres, d.activitat, d.cigarretes, d.refredat, d.febre_temp,
                   d.infeccio, d.canvi_loc, d.temp, d.humitat, d.pm25, d.pred, d.reportat
            FROM daily d JOIN users u ON u.id = d.user_id LEFT JOIN profile p ON p.user_id = u.id
            WHERE u.share_stats = 1 AND u.role = 'pacient'")
    if (nrow(d) == 0) return(d)
    salt <- Sys.getenv("MSAPP_SALT", "dev-salt")
    d$pid <- vapply(d$uid, function(i) paste0("P", substr(bin2hex(hash(charToRaw(paste0(salt, i)))), 1, 8)), character(1))
    d$edat_banda <- cut(d$edat, c(0, 18, 30, 40, 50, 60, 70, 120), right = FALSE,
                        labels = c("<18", "18-29", "30-39", "40-49", "50-59", "60-69", "70+"))
    d$imc <- round(d$pes / (d$altura / 100)^2, 1)
    d$febre_graus <- pmax(ifelse(is.na(d$febre_temp), 37, d$febre_temp) - 37, 0)
    d$data <- as.Date(d$data)
    d |> select(pid, data, sexe, edat_banda, imc, tipus_em, anys_dx, genetica, son, estres, activitat,
                cigarretes, refredat, febre_temp, febre_graus, infeccio, canvi_loc, temp, humitat,
                pm25, pred, reportat)
  })
  observe({
    d <- rs_all(); req(nrow(d) > 0)
    updateSelectizeInput(session, "rs_sexe", choices = sort(unique(na.omit(d$sexe))))
    updateSelectizeInput(session, "rs_em", choices = sort(unique(na.omit(d$tipus_em))))
  })
  rs_f <- reactive({
    d <- rs_all()
    if (nrow(d) == 0) return(d)
    if (length(input$rs_sexe)) d <- d |> filter(sexe %in% input$rs_sexe)
    if (length(input$rs_em))   d <- d |> filter(tipus_em %in% input$rs_em)
    d
  })
  output$rs_kpis <- renderUI({
    d <- rs_f(); if (nrow(d) == 0) return(p("Cap pacient ha compartit dades encara."))
    layout_columns(
      value_box("Pacients", length(unique(d$pid)), theme = "primary"),
      value_box("Registres", nrow(d), theme = "info"),
      value_box("Malestar mitjà", sprintf("%.2f", mean(d$reportat, na.rm = TRUE)), theme = "secondary"),
      value_box("Error abs. model", sprintf("%.2f", mean(abs(d$reportat - d$pred), na.rm = TRUE)), theme = "danger"))
  })
  output$rs_table <- renderDT(datatable(rs_f(), rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_csv <- downloadHandler(
    filename = function() paste0("msapp_dataset_", TODAY(), ".csv"),
    content = function(file) { is_res(); write.csv(rs_f(), file, row.names = FALSE) })
  output$rs_plot_out <- renderPlot({
    is_res(); d <- rs_f(); validate(need(nrow(d) > 0, "Sense dades compartides."))
    th <- theme_minimal(base_size = 13)
    switch(input$rs_plot,
           sexe  = ggplot(d, aes(sexe, reportat)) + geom_boxplot() + labs(x = "Sexe biològic", y = "Malestar") + th,
           temp  = ggplot(d, aes(temp, reportat)) + geom_point(alpha = .4) +
             geom_smooth(method = "loess", formula = y ~ x) + labs(x = "Temperatura (°C)", y = "Malestar") + th,
           son   = ggplot(d, aes(son, reportat)) + geom_point(alpha = .4) +
             geom_smooth(method = "loess", formula = y ~ x) + labs(x = "Hores de son", y = "Malestar") + th,
           em    = ggplot(d, aes(tipus_em, reportat)) + geom_boxplot() + labs(x = "Tipus d'EM", y = "Malestar") + th,
           calib = ggplot(d, aes(pred, reportat)) + geom_point(alpha = .4) + geom_abline(linetype = "dashed") +
             labs(x = "Previst", y = "Reportat") + th,
           cor   = {
             cm <- suppressWarnings(cor(select(d, where(is.numeric)), use = "pairwise.complete.obs"))
             ggplot(as.data.frame(as.table(cm)), aes(Var1, Var2, fill = Freq)) + geom_tile() +
               scale_fill_gradient2(limits = c(-1, 1)) + labs(x = NULL, y = NULL, fill = "r") + th +
               theme(axis.text.x = element_text(angle = 45, hjust = 1))
           })
  })
  rs_fit <- reactive({
    is_res(); d <- rs_f(); req(nrow(d) > 0, length(input$rs_pred) > 0)
    d <- na.omit(d[, c("reportat", "pid", input$rs_pred)])
    validate(need(nrow(d) > 10, "Calen més registres per ajustar el model."))
    if (requireNamespace("lme4", quietly = TRUE) && length(unique(d$pid)) >= 3) {
      list(m = lme4::lmer(reformulate(c(input$rs_pred, "(1 | pid)"), "reportat"), data = d),
           txt = sprintf("Model mixt (lme4), %d registres, %d pacients", nrow(d), length(unique(d$pid))))
    } else {
      list(m = lm(reformulate(input$rs_pred, "reportat"), data = d),
           txt = sprintf("Regressió lineal, %d registres (sense efecte pacient)", nrow(d)))
    }
  })
  output$rs_method <- renderText(rs_fit()$txt)
  output$rs_coefs  <- renderDT({
    cf <- as.data.frame(coef(summary(rs_fit()$m))); cf$terme <- rownames(cf)
    datatable(cf[, c("terme", setdiff(names(cf), "terme"))], rownames = FALSE, options = list(dom = "t")) |>
      formatRound(setdiff(names(cf), "terme"), 3)
  })
}

shinyApp(ui, server)


