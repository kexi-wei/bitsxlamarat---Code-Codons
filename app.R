# ============================================================
#  AvisEM – prototip Shiny per predir el malestar en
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

if (file.exists(".Renviron")) readRenviron(".Renviron")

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

onStop(function() {
  pool::poolClose(con)
})

# CREACIÓ DE LES TAULES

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

dbExecute(con, "
          CREATE TABLE IF NOT EXISTS model (
            user_id INTEGER PRIMARY KEY,
            m TEXT,
            prec TEXT,
            n INTEGER
          )
          ")

dbExecute(con, "ALTER TABLE notes ADD COLUMN IF NOT EXISTS seen INTEGER DEFAULT 0")

dbExecute(con, "ALTER TABLE daily ADD COLUMN IF NOT EXISTS nova_localitat TEXT")

for (s in c(
  "ALTER TABLE users ADD COLUMN IF NOT EXISTS reg_code TEXT",
  "ALTER TABLE users ADD COLUMN IF NOT EXISTS reg_expires DOUBLE PRECISION",
  "ALTER TABLE profile ADD COLUMN IF NOT EXISTS pais TEXT",
  "ALTER TABLE daily ADD COLUMN IF NOT EXISTS tmax DOUBLE PRECISION",
  "ALTER TABLE daily ADD COLUMN IF NOT EXISTS tmin DOUBLE PRECISION",
  "ALTER TABLE daily ADD COLUMN IF NOT EXISTS sol_pct DOUBLE PRECISION",
  "ALTER TABLE daily ADD COLUMN IF NOT EXISTS toca_sol INTEGER",
  "ALTER TABLE forecasts ADD COLUMN IF NOT EXISTS canvi_plan INTEGER",
  "ALTER TABLE forecasts ADD COLUMN IF NOT EXISTS canvi_detall TEXT",
  "CREATE TABLE IF NOT EXISTS sessions (token_hash TEXT PRIMARY KEY, user_id INTEGER, expires DOUBLE PRECISION)"
)) dbExecute(con, s)

dbExecute(con, "CREATE TABLE IF NOT EXISTS medications (id SERIAL PRIMARY KEY, patient_id INTEGER,
  author_id INTEGER, serie TEXT, nom TEXT, dosi TEXT, data TEXT, hora TEXT)")
dbExecute(con, "CREATE TABLE IF NOT EXISTS symptoms (id SERIAL PRIMARY KEY, user_id INTEGER, data TEXT, text TEXT)")

# ADAPTAR LES CONSULTES AL FORMAT DE POSTGRESQL

.pg <- function(sql) {
  n <- lengths(
    regmatches(
      sql,
      gregexpr("?", sql, fixed = TRUE)
    )
  )
  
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

q <- function(sql, ...) {
  params <- list(...)
  if (length(params) > 0) {
    return(
      dbGetQuery(
        con,
        .pg(sql),
        params = params
      )
    )
  } else {
    return(
      dbGetQuery(con, sql)
    )
  }
}

# FUNCIÓ PER MODIFICAR INFORMACIÓ

ex <- function(sql, ...) {
  params <- list(...)
  if (length(params) > 0) {
    return(
      dbExecute(
        con,
        .pg(sql),
        params = params
      )
    )
  } else {
    return(
      dbExecute(con, sql)
    )
  }
}

# ---------- 2. Model: regressió lineal bayesiana ---------------------
FEATS <- c("Intercepció", "Son (h vs 7,5)", "Estrès (0-10)", "Activitat (vs 30 min)",
           "Tabac (per 10 cigarretes)", "Refredat (per nivell)", "Febre (per °C > 37)",
           "Infecció (per nivell)", "Canvi de localitat", "Diferència tèrmica (> 5 °C)",
           "Humitat (vs 50 %)", "PM2.5 (per 10 µg/m³ > 10)")
BETA0 <- c(3.0, -0.5, 0.35, -0.4, 0.5, 0.4, 1.0, 0.7, 0.3, 0.6, 0.2, 0.15)
if (file.exists("prior_betas.csv")) {
  pb <- read.csv("prior_betas.csv", stringsAsFactors = FALSE)
  if (all(FEATS %in% pb$feature))BETA0<-pb$beta[match(FEATS, pb$feature)]
}

claus <- c("intercept", "son", "estres", "activitat", "tabac", "refredat",
           "febre", "infeccio", "canvi_loc", "calor", "humitat", "pm25")
if (dbExistsTable(con, "prior_betas")) {
  pb <- dbGetQuery(con, "SELECT key, beta FROM prior_betas")
  if (all(claus %in% pb$key))BETA0<-pb$beta[match(claus, pb$key)]
}

P0       <- 4     # precisió del prior (1/0.5^2)
SIGMA2   <- 1.5   # variància de soroll de l'observació
W_GLOBAL <- 0.2   # pes del model global (només usuaris que han acceptat compartir)

make_x <- function(son, estres, activitat, cigarretes, refredat, febre_temp, infeccio,
                   canvi_loc, temp, humitat, pm25, sens_calor = 0) {
  mult <- if (isTRUE(as.logical(sens_calor))) 1.5 else 0.5   # fenomen d'Uhthoff
  c(1, son - 7.5, estres, (activitat - 30) / 30, min(cigarretes, 40) / 10,
    refredat, max((febre_temp %||% 37) - 37, 0), infeccio,
    as.numeric(canvi_loc), max(temp - 5, 0) / 5 * mult, (humitat - 50) / 20,
    max(pm25 - 10, 0) / 10)
}

# Malaltia recent a partir de la selecció múltiple + intensitats
inf_vals <- function(sel, ref, feb, inf) list(
  refredat = if ("Refredat" %in% sel) as.numeric(ref %||% 1) else 0,
  febre    = if ("Febre" %in% sel) as.numeric(feb %||% 38) else NA_real_,
  infeccio = if ("Infeccio" %in% sel) as.numeric(inf %||% 1) else 0)

prior_mean <- function(sexe = NA) {
  g <- dbGetQuery(con, "SELECT model.m AS m, profile.sexe AS sexe FROM model
JOIN users ON users.id = model.user_id
LEFT JOIN profile ON profile.user_id = users.id
WHERE users.share_stats = 1 AND model.n >= 7")
  if (nrow(g) == 0) return(BETA0)
  M  <- do.call(rbind, lapply(g$m, fromJSON))
  gm <- colMeans(M)
  if (!is.na(sexe) && sum(g$sexe == sexe, na.rm = TRUE) >= 3)   # intercepció específica per sexe biològic
    gm[1] <- mean(M[which(g$sexe == sexe), 1])
  (1 - W_GLOBAL) * BETA0 + W_GLOBAL * gm
}

get_model <- function(uid) {
  r <- q("SELECT * FROM model WHERE user_id = ?", uid)
  e <- q("SELECT pred, reportat FROM daily WHERE user_id = ? AND pred IS NOT NULL AND reportat IS NOT NULL
ORDER BY data DESC LIMIT 20", uid)
  s2 <- (2 * SIGMA2 + sum((e$reportat-e$pred)^2)) / (2 + nrow(e))
  if (nrow(r) == 0) {
    sx <- q("SELECT sexe FROM profile WHERE user_id = ?", uid)$sexe
    return(list(m = prior_mean(if (length(sx)) sx else NA), P = diag(P0, length(BETA0)), n = 0L, s2 = s2))
  }
  list(m = fromJSON(r$m),P=matrix(fromJSON(r$prec), length(BETA0)), n = r$n, s2 = s2)
}

update_model <- function(uid, x, y) {
  mod <- get_model(uid)
  P1 <- mod$P + tcrossprod(x) / SIGMA2
  m1 <- solve(P1, mod$P%*%mod$m + x * y / SIGMA2)
  ex("INSERT INTO model (user_id, m, prec, n) VALUES (?,?,?,?)
ON CONFLICT (user_id) DO UPDATE SET m = EXCLUDED.m, prec = EXCLUDED.prec, n = EXCLUDED.n", uid,
     as.character(toJSON(as.numeric(m1), digits = NA)),
     as.character(toJSON(as.numeric(P1), digits = NA)), mod$n + 1L)
}

predict_mod <- function(mod, x) {
  mu <- sum(mod$m * x)
  v  <- (mod$s2%||%SIGMA2)+as.numeric(t(x)%*%solve(mod$P, x))
  list(mu = min(max(mu, 0), 10), sd = sqrt(v))
}

# Calibratge de les prediccions "de demà" amb el que l'usuari va reportar després
calib_info <- function(uid) {
  f <- q("SELECT pred_raw, reportat, rating, direccio FROM forecasts
WHERE user_id = ? AND reportat IS NOT NULL AND COALESCE(canvi_plan, 0) = 0 ORDER BY target_date DESC LIMIT 30", uid)
  n <- nrow(f)
  if (n == 0) return(list(bias = 0, rmse = NA_real_, mae = NA_real_, rating = NA_real_, n = 0))
  r <- f$reportat-f$pred_raw
  w <- 0.9^(seq_len(n) - 1)                         # més pes als dies recents
  list(bias = sum(w * r) / (sum(w) + 3),            # contracció cap a 0 amb poques dades
       rmse = sqrt(mean(r^2)), mae = mean(abs(r)),
       rating = if (any(!is.na(f$rating)))mean(f$rating, na.rm = TRUE) else NA_real_, n = n)
}

forecast_for <- function(uid, x) {
  pr <- predict_mod(get_model(uid), x)
  ci <- calib_info(uid)
  mu <- min(max(pr$mu+ci$bias, 0), 10)
  sd <- if (ci$n>=5)max(pr$sd, ci$rmse) else pr$sd * 1.15  # les entrades de demà són planificades
  list(mu = mu, sd = sd, raw = pr$mu, ci = ci)
}

# ============================================================
# 3. DADES AMBIENTALS (OPEN-METEO)
# ============================================================

num <- function(valors) {
  vapply(
    valors,
    function(valor) {
      if (is.null(valor)) {
        return(NA_real_)
      }
      as.numeric(valor)
    },
    numeric(1)
  )
}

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
    
    list(
      lat = resposta$results[[1]]$latitude,
      lon = resposta$results[[1]]$longitude,
      pais = resposta$results[[1]]$country_code
    )
  }, error = function(e) {
    return(NULL)
  })
}

fetch_env <- function(lat, lon) {
  tryCatch({
    resposta_meteo <- request(
      "https://api.open-meteo.com/v1/forecast"
    ) |>
      req_url_query(
        latitude = lat,
        longitude = lon,
        current = "temperature_2m,relative_humidity_2m,surface_pressure",
        daily = "temperature_2m_max,temperature_2m_min,sunshine_duration,daylight_duration",
        timezone = "auto", forecast_days = 1
      ) |>
      req_timeout(8) |>
      req_perform() |>
      resp_body_json()
    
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
    
    list(
      tmax = num(resposta_meteo$daily$temperature_2m_max)[1],
      tmin = num(resposta_meteo$daily$temperature_2m_min)[1],
      sol = round(100 * num(resposta_meteo$daily$sunshine_duration)[1] / num(resposta_meteo$daily$daylight_duration)[1]),
      temp = resposta_meteo$current$temperature_2m,
      hum = resposta_meteo$current$relative_humidity_2m,
      pres = resposta_meteo$current$surface_pressure,
      pm25 = resposta_aire$current$pm2_5 %||% NA_real_
    )
  }, error = function(e) {
    return(NULL)
  })
}

fetch_env_tomorrow <- function(lat, lon) {
  tryCatch({
    dia_dema <- as.character(TODAY() + 1)
    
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
    
    hores_dema <- substr(
      unlist(resposta_meteo$hourly$time),
      1,
      10
    ) == dia_dema
    
    temperatures <- num(
      resposta_meteo$hourly$temperature_2m
    )[hores_dema]
    
    humitats <- num(
      resposta_meteo$hourly$relative_humidity_2m
    )[hores_dema]
    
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
    
    list(
      tmin = min(temperatures, na.rm = TRUE),
      temp = max(temperatures, na.rm = TRUE),
      hum = mean(humitats, na.rm = TRUE),
      pm25 = pm25
    )
  }, error = function(e) {
    return(NULL)
  })
}

# ---------- 4. Despeses ---------------------------------------------
CATS <- c("Medicació", "Visites / proves", "Teràpies (fisio, psico…)", "Transport",
          "Adaptacions de la llar", "Altres")

expense_forecast <- function(uid) {
  e <- q("SELECT substr(data,1,7) AS mes, SUM(quantitat) AS total FROM expenses
WHERE user_id = ? GROUP BY mes ORDER BY mes", uid)
  if (nrow(e) == 0) return(NULL)
  d <- q("SELECT substr(data,1,7) AS mes, AVG(reportat) AS malestar FROM daily
WHERE user_id = ? GROUP BY mes", uid)
  j <- inner_join(e, d, by = "mes")
  if (nrow(j) >= 4) {
    fit <- lm(total ~ malestar, data = j)
    list(valor = max(0, unname(predict(fit, data.frame(malestar = tail(j$malestar, 1))))),
         metode = "regressió despesa ~ malestar mitjà del mes (últim mes com a referència)")
  } else {
    list(valor = mean(tail(e$total, 3)),
         metode = "mitjana dels últims mesos (calen ≥4 mesos amb registres diaris per al model)")
  }
}

# ---------- 5. Correu i contrasenyes --------------------------------
hash_tok <- function(tok) bin2hex(hash(charToRaw(tolower(trimws(tok)))))

send_mail <- function(to, subject, body) {
  host <- Sys.getenv("MSAPP_SMTP_HOST")
  if (!nzchar(host) || !requireNamespace("emayili", quietly = TRUE)) {
    message("[MODE DESENVOLUPAMENT: SMTP no configurat] Correu per a ", to, " — ", subject, "\n", body)
    return(invisible(FALSE))
  }
  tryCatch({
    em <- emayili::envelope(to = to, from = Sys.getenv("MSAPP_SMTP_FROM"), subject = subject)
    em <- emayili::text(em, body)
    smtp <- emayili::server(host = host, port = as.integer(Sys.getenv("MSAPP_SMTP_PORT", "587")),
                            username = Sys.getenv("MSAPP_SMTP_USER"),
                            password = Sys.getenv("MSAPP_SMTP_PASS"))
    smtp(em, verbose = FALSE); invisible(TRUE)
  }, error = function(e) { message("Error enviant correu: ", conditionMessage(e)); invisible(FALSE) })
}

valid_email <- function(x) grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", x)

san_choices <- function() {
  s <- q("SELECT id, nom, username FROM users WHERE role = 'sanitari' AND terms_at IS NOT NULL ORDER BY nom")
  lab <- ifelse(is.na(s$nom)|s$nom == "", s$username,paste0(s$nom, " (", s$username, ")"))
  c("— Cap sanitari assignat —" = "", setNames(s$id, lab))
}

# ---------- 6. Termes i condicions (prototip) -----------------------
terms_modal <- function(role) modalDialog(
  title = "Termes i condicions (prototip)", easyClose = FALSE, size = "l",
  p("Aquesta aplicació és un prototip d'investigació/docència. ",
    strong("No és un producte sanitari"), " ni substitueix el criteri del teu equip mèdic."),
  tags$ul(
    tags$li("Les dades de salut són dades de categoria especial (RGPD, art. 9): només es tracten amb el teu consentiment explícit."),
    tags$li("Un sanitari només veu les dades dels pacients que l'han triat com a sanitari de referència."),
    tags$li("Els investigadors només accedeixen a dades pseudonimitzades de pacients que han acceptat compartir-les."),
    tags$li("Pots exportar o esborrar les teves dades en qualsevol moment (pendent d'implementar).")),
  checkboxInput("acc_terms", "He llegit i accepto els termes i condicions", FALSE),
  if (role == "pacient") checkboxInput("acc_share",
                                       "(Opcional) Accepto compartir estadístiques pseudonimitzades per millorar el model general d'altres usuaris i per a recerca", FALSE),
  footer = actionButton("terms_ok", "Continua", class = "btn-primary"))

COL <- list(
  brand = "#1D4ED8", ink = "#0F172A", muted = "#64748B", grid = "#E2E8F0",
  good = "#15803D", mid = "#B45309", bad = "#B91C1C",
  good_bg = "#DCFCE7", mid_bg = "#FEF3C7", bad_bg = "#FEE2E2",
  worse = "#D55E00", better = "#0072B2"
)
CAT_PAL <- c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#999999")

sev_col <- function(x) if (x < 3.5) COL$good else if (x<6.5)COL$mid else COL$bad

sev_emoji <- function(x) if (x < 3.5) "😊" else if (x < 6.5) "😐" else "😣"

theme_ms <- function(base = 12) {
  theme_minimal(base_size = base) +
    theme(
      text = element_text(colour = COL$ink),
      plot.title = element_text(face = "bold"),
      axis.text = element_text(colour = COL$muted),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = COL$grid),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom"
    )
}

# (10) Missatges informatius en lloc d'errors
segur <- function(msg, f) tryCatch(f(),
  shiny.silent.error = function(e) stop(e),
  error = function(e) { message(msg, " | ", conditionMessage(e)); validate(need(FALSE, msg)) })
plot_segur <- function(msg, f) renderPlot(segur(msg, function() {
  p <- f(); if (inherits(p, "ggplot")) print(p) }))
dt_segur <- function(msg, f) DT::renderDT(segur(msg, f))

# (3, 15) Sessió i tecla Enter
extra_js <- "
$(document).on('shiny:connected', function() {
  Shiny.setInputValue('saved_token', localStorage.getItem('msapp_token') || '', {priority:'event'});
});
Shiny.addCustomMessageHandler('save_token', function(t){ localStorage.setItem('msapp_token', t); });
Shiny.addCustomMessageHandler('clear_token', function(x){ localStorage.removeItem('msapp_token'); });
$(document).on('keydown', '#li_user, #li_pw', function(e) {
  if (e.key === 'Enter') { $('#li_user, #li_pw').trigger('change');
    setTimeout(function(){ $('#li_go').click(); }, 150); }
});
"
# (10, 11) CSS
extra_css <- "
.shiny-output-error-validation { color:#0f172a !important; }
.sel-bar { display:flex; gap:.75rem; align-items:flex-end; flex-wrap:wrap;
           position:relative; z-index:50; overflow:visible; margin-bottom:1rem; }
"

# ---- Calendari de medicació (mes) i previsió de 7 dies
cal_medicacio <- function(df, primer) {
  dies <- seq(primer, seq(primer, by = "month", length.out = 2)[2] - 1, by = "day")
  cel <- c(rep(list(tags$td()), as.integer(format(primer, "%u")) - 1), lapply(seq_along(dies), function(i) {
    m <- df[df$data == as.character(dies[i]), ]
    tags$td(style = if (dies[i] == TODAY()) "background:#ccfbf1", strong(i),
      lapply(seq_len(nrow(m)), function(k) div(class = "small", paste(m$hora[k], m$nom[k], m$dosi[k]))))
  }))
  tags$div(style = "overflow-x:auto", tags$table(class = "table table-bordered",
    tags$thead(tags$tr(lapply(c("Dl", "Dt", "Dc", "Dj", "Dv", "Ds", "Dg"), tags$th))),
    tags$tbody(lapply(split(cel, ceiling(seq_along(cel) / 7)), tags$tr))))
}
temps_7dies <- function(lat, lon) tryCatch({
  d <- request("https://api.open-meteo.com/v1/forecast") |>
    req_url_query(latitude = lat, longitude = lon, forecast_days = 8, timezone = "auto",
      daily = "temperature_2m_max,temperature_2m_min,relative_humidity_2m_mean") |>
    req_timeout(8) |> req_perform() |> resp_body_json()
  data.frame(dif = num(d$daily$temperature_2m_max) - num(d$daily$temperature_2m_min),
             hum = num(d$daily$relative_humidity_2m_mean))[-1, ]
}, error = function(e) NULL)

# ---------- 7. UI ---------------------------------------------------
auth_ui <- div(
  class = "auth-bg",
  div(
    class = "auth-card",
    div(
      class = "auth-brand",
      div(class = "auth-logo", "MS"),
      h3("AvisEM", class = "auth-title"),
      p("Seguiment personalitzat de l'esclerosi múltiple", class = "auth-subtitle")
    ),
    navset_pill(
      id = "auth_tabs",
      nav_panel(
        "Inicia sessió",
        div(
          class = "auth-pane",
          textInput("li_user", "Usuari o correu", placeholder = "nom@exemple.com", width = "100%"),
          passwordInput("li_pw", "Contrasenya", placeholder = "••••••••", width = "100%"),
          actionButton("li_go", "Entra", class = "btn-auth-primary w-100 mt-2")
        )
      ),
      nav_panel(
        "Registre",
        div(
          class = "auth-pane",
          radioButtons(
            "rg_role", "Sóc…",
            c("Pacient" = "pacient", "Sanitari" = "sanitari", "Investigador" = "investigador"),
            inline = TRUE
          ),
          conditionalPanel("input.rg_role != 'pacient'", textInput("rg_nom", "Nom i cognoms", width = "100%"),
            textInput("rg_user", "Nom d'usuari", width = "100%")),
          conditionalPanel("input.rg_role == 'pacient'", textInput("rg_reg", "Codi de registre", width = "100%")),
          textInput("rg_email", "Correu electrònic", width = "100%"),
          passwordInput("rg_pw", "Contrasenya (mín. 8 caràcters)", width = "100%"),
          passwordInput("rg_pw2", "Repeteix la contrasenya", width = "100%"),
          conditionalPanel(
            "input.rg_role == 'sanitari'",
            textInput("rg_colegiat", "Número de col·legiat", width = "100%")
          ),
          conditionalPanel(
            "input.rg_role == 'investigador'",
            passwordInput("rg_code", "Codi d'accés d'investigador", width = "100%")
          ),
          actionButton("rg_go", "Crea el compte", class = "btn-auth-primary w-100 mt-2")
        )
      ),
      nav_panel(
        "Recuperar",
        div(
          class = "auth-pane",
          p("1. Indica el teu correu i t'enviarem un codi (caduca en 30 minuts).", class = "auth-hint"),
          textInput("fp_email", "Correu electrònic", width = "100%"),
          actionButton("fp_send", "Envia el codi", class = "btn-auth-secondary w-100 mb-3"),
          hr(class = "auth-divider"),
          p("2. Introdueix el codi rebut i la nova contrasenya.", class = "auth-hint"),
          textInput("fp_code", "Codi", width = "100%"),
          passwordInput("fp_pw", "Nova contrasenya (mín. 8 caràcters)", width = "100%"),
          actionButton("fp_reset", "Canvia la contrasenya", class = "btn-auth-primary w-100 mt-2")
        )
      )
    )
  )
)

stats_panels <- function() tagList(
  uiOutput("kpis"),
  layout_columns(col_widths = c(7, 5),
                 card(card_header("Malestar: reportat vs previst"), plotOutput("p_time", height = 300)),
                 card(card_header("Què t'influeix més"), plotOutput("p_drivers", height = 300))),
  layout_columns(col_widths = c(5, 7),
                 card(card_header("Calendari de malestar"), plotOutput("p_cal", height = 260)),
                 card(card_header("Malestar segons cada factor"), plotOutput("p_factors", height = 260))),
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
  head <- div(
    class = "med-topbar",
    div(
      class = "med-brand-group",
      span(class = "med-app-pill", "AvisEM"),
      div(
        class = "med-user-badge",
        span(class = "med-user-dot"),
        textOutput("whoami", inline = TRUE)
      ),
      if (role == "pacient") actionButton("open_profile", icon("user"), class = "btn-med-info", title = "El meu perfil")
    ),
    actionButton("logout", "Surt", class = "btn-med-danger")
  )
  
  body <- if (role == "sanitari") {
    tagList(
      div(class = "sel-bar",
          selectInput("pat_sel", "Pacient assignat", choices = NULL),
          actionButton("new_pat", "+ Nou pacient", class = "btn-med-success mb-3"),
          actionButton("edit_pat", "Perfil clínic", class = "btn-med-info mb-3")),
      navset_card_tab(
        nav_panel("Estadístiques", stats_panels()),
        nav_panel("Evolució i simulació",
          card(card_header("Evolució del malestar"), plotOutput("s_evol", height = 300)),
          card(card_header("Simulació dels pròxims 7 dies"),
            layout_columns(
              sliderInput("s_son", "Hores de son", 0, 12, 7, step = 0.5),
              sliderInput("s_estres", "Estrès", 0, 10, 4),
              numericInput("s_act", "Activitat (min)", 30, 0, 300),
              numericInput("s_cig", "Cigarretes", 0, 0, 80)),
            plotOutput("s_sim", height = 300), uiOutput("s_nota"))),
        nav_panel("Medicació",
          card(textInput("m_nom", "Medicament"), textInput("m_dosi", "Dosi"),
            textInput("m_hora", "Hora", "09:00"),
            dateRangeInput("m_dates", "Des de / fins a", TODAY(), TODAY()),
            numericInput("m_cada", "Repetir cada quants dies", 1, 1, 365),
            actionButton("m_add", "Programa", class = "btn-med-success")),
          card(dateInput("m_mes", "Mes a mostrar", TODAY()), uiOutput("cal_san"),
            DTOutput("t_med"), actionButton("m_del", "Elimina la pauta seleccionada", class = "btn-med-danger"))),
        nav_panel("Símptomes del pacient", card(DTOutput("t_sym_san"))),
        nav_panel("Comentaris clínics",
          card(textAreaInput("note_txt", "Observacions", rows = 4),
               checkboxInput("note_vis", "Visible per al pacient", TRUE),
               actionButton("note_add", "Desa el comentari", class = "btn-med-success")),
          card(DTOutput("t_notes"), actionButton("note_del", "Elimina", class = "btn-med-danger")))
      )
    )

  } else if (role == "investigador") {
    navset_card_tab(
      nav_panel(
        "Dataset",
        div(class = "med-info-banner",
            strong("Dades pseudonimitzades: "),
            em("només s'inclouen pacients que han acceptat compartir estadístiques.")),
        layout_columns(
          col_widths = c(4, 4, 4),
          selectizeInput("rs_sexe", "Sexe biològic", NULL, multiple = TRUE),
          selectizeInput("rs_em", "Tipus d'EM", NULL, multiple = TRUE),
          div(style = "padding-top: 1.65rem;",
              downloadButton("dl_csv", "Descarrega CSV", class = "btn-med-info"))
        ),
        uiOutput("rs_kpis"),
        DTOutput("rs_table")
      ),
      nav_panel(
        "Gràfics",
        selectInput("rs_plot", "Tipus de gràfic", c(
          "Malestar per sexe biològic" = "sexe", "Malestar vs temperatura" = "temp",
          "Malestar vs hores de son" = "son", "Malestar per tipus d'EM" = "em",
          "Previst vs reportat (calibratge)" = "calib", "Matriu de correlacions" = "cor"
        )),
        plotOutput("rs_plot_out", height = 430)
      ),
      nav_panel(
        "Anàlisi",
        selectizeInput(
          "rs_pred", "Variables explicatives (resposta: malestar reportat)",
          c("son", "estres", "activitat", "cigarretes", "refredat", "febre_graus", "infeccio",
            "canvi_loc", "temp", "humitat", "pm25", "sexe", "tipus_em"),
          selected = c("son", "estres", "temp"), multiple = TRUE
        ),
        span(class = "med-info-note",
             "S'ajusta un model mixt (lme4) si hi ha ≥3 pacients; en cas contrari, regressió lineal."),
        verbatimTextOutput("rs_method"),
        DTOutput("rs_coefs")
      ),
      nav_panel(
        "Simulació",
        layout_columns(
          col_widths = c(5, 7),
          card(
            card_header("1. Escenari"),
            selectInput("sim_model", "Coeficients del model", c(
              "Model inicial" = "inicial",
              "Combinat amb pacients que comparteixen dades" = "combinat",
              "Pacient virtual entrenat (bloc 3)" = "entrenat"
            )),
            sliderInput("sim_son", "Hores de son", 0, 12, 7, step = 0.5),
            sliderInput("sim_estres", "Estrès (0-10)", 0, 10, 4),
            numericInput("sim_act", "Activitat física (minuts)", 30, 0, 300),
            numericInput("sim_cig", "Cigarretes", 0, 0, 80),
            sliderInput("sim_ref", "Intensitat del refredat (0-3)", 0, 3, 0),
            numericInput("sim_feb", "Temperatura corporal (°C)", 36.5, 35, 42, 0.1),
            sliderInput("sim_inf", "Intensitat de la infecció (0-3)", 0, 3, 0),
            checkboxInput("sim_loc", "Canvi de localitat"),
            numericInput("sim_temp", "Diferència tèrmica (°C)", 8),
            numericInput("sim_hum", "Humitat (%)", 50),
            numericInput("sim_pm", "PM2.5 (µg/m³)", 10),
            checkboxInput("sim_calor", "Sensible a la calor", TRUE)
          ),
          card(
            card_header("2. Predicció de l'escenari"),
            uiOutput("sim_pred"),
            selectInput("sim_var", "Variable a fer variar", c(
              "Hores de son" = "son", "Estrès" = "estres", "Activitat (min)" = "activitat",
              "Cigarretes" = "cigarretes", "Temperatura (°C)" = "temp",
              "Humitat (%)" = "humitat", "PM2.5 (µg/m³)" = "pm25"
            )),
            plotOutput("sim_curve", height = 280)
          )
        ),
        card(
          card_header("3. Entrenament virtual d'un pacient"),
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            sliderInput("sim_dies", "Dies de registre", 5, 1095, 180),
            sliderInput("sim_soroll", "Soroll diari (σ)", 0.3, 3, 1, step = 0.1),
            sliderInput("sim_desv", "Quant difereix aquest pacient de la mitjana (0 = gens)", 0, 1.5, 0.5, step = 0.1),
            numericInput("sim_seed", "Llavor aleatòria", 1, 1, 9999)
          ),
          actionButton("sim_run", "Executa la simulació", class = "btn-med-success"),
          span(class = "med-info-note", "Mostra com varia l'interval de predicció i l'error a mesura que el model s'entrena."),
          plotOutput("sim_train", height = 300)
        )
      )
    )
  } else {
    navset_card_tab(
      id = "tabs_pacient",
      nav_panel(
        "Avui",
        uiOutput("survey_ui"),
        card(card_header("Com et trobes avui? Comentaris i símptomes"),
          checkboxGroupInput("sym_tipus", NULL, inline = TRUE,
            c("Tremolor a les mans", "Visió alterada", "Fatiga", "Formigueig", "Equilibri", "Dolor")),
          textAreaInput("sym_txt", "Explica-ho (opcional)", rows = 2),
          actionButton("sym_add", "Desa el comentari", class = "btn-med-success"),
          DTOutput("t_sym")),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("1. Registre d'hàbits i símptomes"),
            sliderInput("son", "Hores de son", 0, 12, 7, step = 0.5),
            sliderInput("estres", "Nivell d'estrès (0-10)", 0, 10, 4),
            numericInput("activitat", "Activitat física (minuts)", 30, 0, 300),
            numericInput("cigarretes", "Cigarretes fumades avui", 0, 0, 80),
            infeccions_ui(),
            checkboxInput("canvi_loc", "Canvi de localitat avui"),
            conditionalPanel(
              "input.canvi_loc",
              textInput("nova_localitat", "Nova localitat", width = "100%")
            )
          ),
          card(
            card_header("2. Estimació i valoració real"),
            uiOutput("pred_box"),
            hr(),
            sliderInput("reportat", "Com et sents realment? (😊 0 = molt bé, 10 = molt malament 😣)", 0, 10, 4, step = 0.5),
            actionButton("save_daily", "Desa el registre d'avui", class = "btn-med-success"),
            span(class = "med-info-note", "En desar, s'actualitza el teu model bayesià personalitzat.")
          )
        ),
        card(
          card_header("3. Condicions ambientals actuals"),
          div(class = "med-info-banner",
              strong("Dades meteorològiques: "),
              em("es carreguen a partir de la localitat del teu perfil o, si avui has canviat de localitat, de la nova localitat.")),
          actionButton("get_env", "Obté ambient actual", class = "btn-med-info"),
          br(),
          layout_columns(
            numericInput("temp_in", "Temperatura (°C)", 20),
            numericInput("hum_in", "Humitat (%)", 50),
            numericInput("pres_in", "Pressió (hPa)", 1013),
            numericInput("pm_in", "PM2.5 (µg/m³)", 10)
          ),
          uiOutput("sol_txt"), checkboxInput("toca_sol", "Avui m'ha tocat el sol")
        )
      ),
      nav_panel(
        "Demà",
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("1. Planificació per a demà"),
            sliderInput("son_d", "Hores de son previstes", 0, 12, 7, step = 0.5),
            sliderInput("estres_d", "Estrès esperat (0-10)", 0, 10, 4),
            numericInput("act_d", "Activitat prevista (minuts)", 30, 0, 300),
            numericInput("cig_d", "Cigarretes previstes", 0, 0, 80),
            checkboxInput("cont_malalt", "Espero seguir amb la malaltia marcada a «Avui» (refredat/febre/infecció)"),
            checkboxInput("canvi_d", "Canvi de localitat demà"),
            conditionalPanel(
              "input.canvi_d",
              textInput("nova_localitat_d", "Nova localitat", width = "100%")
            ),
            hr(),
            actionButton("get_env_d", "Obté previsió meteo", class = "btn-med-info"),
            span(class = "med-info-note mb-2", "Consulta automàtica a Open-Meteo segons la teva localitat."),
            layout_columns(
              numericInput("temp_d", "Temp. màx. (°C)", 22),
              numericInput("tmin_d", "Temp. mín. (°C)", 15),
              numericInput("hum_d", "Humitat (%)", 50),
              numericInput("pm_d", "PM2.5 (µg/m³)", 10)
            )
          ),
          card(
            card_header("2. Predicció calibrada per a demà"),
            uiOutput("fc_box"),
            actionButton("save_fc", "Desa la predicció", class = "btn-med-success"),
            span(class = "med-info-note", "Demà et preguntarem com d'encertada ha estat per calibrar el model.")
          )
        )
      ),
      nav_panel(
        "Despeses",
        layout_columns(
          col_widths = c(4, 8),
          card(
            card_header("Nou registre de despesa"),
            dateInput("e_data", "Data", TODAY()),
            selectInput("e_cat", "Categoria", CATS),
            numericInput("e_q", "Import (€)", 0, 0),
            textInput("e_nota", "Nota opcional"),
            actionButton("e_add", "Afegeix despesa", class = "btn-med-success")
          ),
          card(card_header("Previsió i historial"), uiOutput("e_forecast"), uiOutput("preus"), DTOutput("t_exp"))
        )
      ),
      nav_panel("Medicació", card(dateInput("p_mes", "Mes a mostrar", TODAY()), uiOutput("cal_pac"))),
      nav_panel("Estadístiques", stats_panels()),
      nav_panel(
        title = tagList("Comentaris del sanitari", uiOutput("badge_notes", inline = TRUE)),
        value = "notes",
        card(
          card_header("Notes del teu equip mèdic"),
          DTOutput("t_my_notes")
        )
      )
    )
  }
  
  div(class = "med-shell", head, body)
}

auth_css <- "
/* Fondo: casi blanco con dos halos azules muy suaves */
.auth-bg {
  position: fixed;
  inset: 0;
  z-index: 10;
  overflow-y: auto;
  display: flex;
  padding: 2rem 1rem;
  background:
    radial-gradient(circle at 10% 0%, rgba(37, 99, 235, 0.10), transparent 40%),
    radial-gradient(circle at 100% 100%, rgba(37, 99, 235, 0.08), transparent 45%),
    #f6f8fc;
  font-family: 'Inter', 'Segoe UI', system-ui, -apple-system, sans-serif;
}

/* Tarjeta blanca centrada */
.auth-card {
  margin: auto;
  width: 100%;
  max-width: 420px;
  padding: 2.4rem 2.2rem 2rem 2.2rem;
  border-radius: 24px;
  background: #ffffff;
  border: 1px solid #e5e9f2;
  box-shadow: 0 1px 2px rgba(15, 23, 42, 0.04),
              0 12px 40px rgba(15, 23, 42, 0.08);
  color: #0f172a;
}

/* Cabecera */
.auth-brand { text-align: center; margin-bottom: 1.6rem; }
.auth-logo {
  width: 48px; height: 48px;
  margin: 0 auto 0.9rem auto;
  border-radius: 14px;
  background: #2563eb;
  display: flex; align-items: center; justify-content: center;
  font-weight: 700; font-size: 1.1rem; color: #ffffff;
  letter-spacing: 0.5px;
}
.auth-title { margin: 0; font-weight: 600; color: #0f172a; font-size: 1.5rem; }
.auth-subtitle { margin: 0.35rem 0 0 0; font-size: 0.88rem; color: #64748b; }

/* Pestañas estilo subrayado (como Google) */
.auth-card .nav-pills {
  display: flex;
  gap: 0;
  padding: 0;
  margin-bottom: 1.5rem;
  border-bottom: 1px solid #e5e9f2;
  background: transparent;
  border-radius: 0;
}
.auth-card .nav-pills .nav-item { flex: 1; text-align: center; }
.auth-card .nav-pills .nav-link {
  color: #64748b;
  font-size: 0.9rem;
  font-weight: 500;
  background: transparent;
  border-radius: 0;
  border-bottom: 2px solid transparent;
  padding: 0.6rem 0.4rem;
  margin-bottom: -1px;
  transition: color 0.15s ease, border-color 0.15s ease;
}
.auth-card .nav-pills .nav-link:hover { color: #0f172a; }
.auth-card .nav-pills .nav-link.active {
  background: transparent;
  color: #2563eb;
  border-bottom-color: #2563eb;
}

/* Etiquetas e input$s */
.auth-pane .control-label,
.auth-pane label {
  color: #334155;
  font-size: 0.84rem;
  font-weight: 500;
  margin-bottom: 0.3rem;
}
.auth-pane .form-control {
  background-color: #ffffff;
  border: 1px solid #cbd5e1;
  color: #0f172a;
  border-radius: 10px;
  padding: 0.65rem 0.9rem;
  transition: border-color 0.15s ease, box-shadow 0.15s ease;
}
.auth-pane .form-control:hover { border-color: #94a3b8; }
.auth-pane .form-control:focus {
  background-color: #ffffff;
  color: #0f172a;
  border-color: #2563eb;
  box-shadow: 0 0 0 4px rgba(37, 99, 235, 0.15);
}
.auth-pane .form-control::placeholder { color: #94a3b8; }
.auth-pane .form-check-label { color: #334155; }
.auth-pane .form-check-input:checked {
  background-color: #2563eb;
  border-color: #2563eb;
}
.auth-hint { font-size: 0.84rem; color: #64748b; margin-bottom: 0.75rem; }
.auth-divider { border-color: #e5e9f2; margin: 1.25rem 0; opacity: 1; }

/* Botones */
.btn-auth-primary {
  background: #2563eb;
  border: none;
  color: #ffffff !important;
  font-weight: 600;
  padding: 0.7rem 1rem;
  border-radius: 10px;
  transition: background 0.15s ease, box-shadow 0.15s ease;
}
.btn-auth-primary:hover {
  background: #1d4ed8;
  box-shadow: 0 6px 16px rgba(37, 99, 235, 0.25);
}

.btn-auth-secondary {
  background: #eff4ff;
  border: 1px solid transparent;
  color: #2563eb !important;
  font-weight: 600;
  padding: 0.6rem 1rem;
  border-radius: 10px;
}
.btn-auth-secondary:hover { background: #dbe7ff; }
"

med_css <- "
/* Fondo general luminoso y tipografía limpia */
body {
  background-color: #f3f6fa;
  color: #1e293b;
  font-family: 'Inter', 'Segoe UI', system-ui, -apple-system, sans-serif;
}
.med-shell {
  max-width: 1220px;
  margin: 0 auto;
  padding: 0.85rem 1rem 2.5rem 1rem;
}

/* Cabecera superior estilo portal de salud (degradado Marino -> Turquesa) */
.med-topbar {
  display: flex;
  justify-content: space-between;
  align-items: center;
  background: linear-gradient(135deg, #0f3d68 0%, #0d9488 100%);
  border-radius: 14px;
  padding: 0.75rem 1.25rem;
  margin-bottom: 1.1rem;
  box-shadow: 0 6px 18px rgba(15, 61, 104, 0.14);
  color: #ffffff;
}
.med-brand-group {
  display: flex;
  align-items: center;
  gap: 0.75rem;
  flex-wrap: wrap;
}
.med-app-pill {
  background: rgba(255, 255, 255, 0.18);
  border: 1px solid rgba(255, 255, 255, 0.28);
  color: #ffffff;
  font-weight: 700;
  font-size: 0.82rem;
  letter-spacing: 0.4px;
  padding: 0.22rem 0.65rem;
  border-radius: 999px;
}
.med-user-badge {
  display: inline-flex;
  align-items: center;
  gap: 0.45rem;
  font-weight: 600;
  font-size: 0.94rem;
  color: #ffffff;
}
.med-user-dot {
  width: 8px; height: 8px;
  border-radius: 50%;
  background: #5eead4;
  box-shadow: 0 0 0 3px rgba(94, 234, 212, 0.25);
}

/* Pestañas de navegación con acento Turquesa */
.med-shell .nav-tabs {
  border-bottom: 2px solid #dce4ee;
  gap: 0.25rem;
  background: #ffffff;
  padding: 0.45rem 0.65rem 0 0.65rem;
  border-radius: 12px 12px 0 0;
}
.med-shell .nav-tabs .nav-link {
  color: #475569;
  font-weight: 600;
  font-size: 0.91rem;
  padding: 0.55rem 0.95rem;
  border: none;
  border-bottom: 3px solid transparent;
  border-radius: 8px 8px 0 0;
  transition: color 0.15s ease, background-color 0.15s ease;
}
.med-shell .nav-tabs .nav-link:hover {
  color: #0d9488;
  background: #f0fdfa;
}
.med-shell .nav-tabs .nav-link.active {
  color: #0f766e;
  background: #f0fdfa;
  border-bottom: 3px solid #0d9488;
}

/* Tarjetas blancas con detalle sutil en el encabezado */
.med-shell .card {
  background: #ffffff;
  border: 1px solid #dce4ee;
  border-radius: 12px;
  box-shadow: 0 2px 6px rgba(15, 23, 42, 0.03);
  margin-bottom: 1rem;
}
.med-shell .card-header {
  background: #f8fafc;
  border-bottom: 1px solid #e2e8f0;
  border-left: 4px solid #0d9488;
  font-weight: 700;
  color: #0f172a;
  font-size: 0.96rem;
  padding: 0.68rem 1rem;
}

/* Jerarquía: Negrita para preguntas principales, Cursiva para info adicional */
.med-shell .control-label {
  font-weight: 600;
  color: #1e293b;
  font-size: 0.9rem;
  margin-bottom: 0.25rem;
}
.med-info-note {
  display: block;
  font-style: italic;
  font-size: 0.83rem;
  color: #526071;
  margin-top: 0.35rem;
  line-height: 1.35;
}
.med-info-banner {
  background: #eff6ff;
  border-left: 4px solid #1d4ed8;
  color: #1e3a8a;
  padding: 0.65rem 0.9rem;
  border-radius: 8px;
  font-size: 0.88rem;
  margin-bottom: 1rem;
}
.med-info-banner em { color: #334155; }

/* Toque turquesa en sliders y checkboxes para quitar el gris apagado */
.med-shell .irs--shiny .irs-bar,
.med-shell .irs--shiny .irs-single {
  background-color: #0d9488;
  border-color: #0d9488;
}
.med-shell .irs--shiny .irs-handle {
  border: 2px solid #0d9488;
}
.med-shell .form-check-input:checked {
  background-color: #0d9488;
  border-color: #0d9488;
}

/* Inputs proporcionales */
.med-shell .shiny-input-container:not(.shiny-input-container-inline) {
  max-width: 420px;
}
.med-shell .form-control, .med-shell .form-select {
  min-height: 36px;
  max-height: 42px;
  border-color: #cbd5e1;
  border-radius: 8px;
}
.med-shell .form-control:focus, .med-shell .form-select:focus {
  border-color: #0d9488;
  box-shadow: 0 0 0 3px rgba(13, 148, 136, 0.16);
}
.med-shell textarea.form-control {
  max-height: 140px;
  max-width: 620px;
}

/* BOTONES PROPORCIONALES (mínimos y máximos estrictos) */
.btn.btn-med-success,
.btn.btn-med-info,
.btn.btn-med-danger {
  display: inline-flex;
  align-items: center;
  justify-content: center;
  gap: 0.4rem;
  width: auto;
  border-radius: 8px;
  font-weight: 600;
  white-space: nowrap;
  transition: background-color 0.15s ease, transform 0.1s ease;
}

/* Verde: afirmar / guardar */
.btn.btn-med-success {
  min-width: 160px;
  max-width: 280px;
  min-height: 38px;
  max-height: 44px;
  padding: 0.45rem 1.1rem;
  background-color: #15803d;
  border: 1px solid #15803d;
  color: #ffffff !important;
  font-size: 0.9rem;
}
.btn.btn-med-success:hover { background-color: #166534; }

/* Azul: información / consultar datos */
.btn.btn-med-info {
  min-width: 140px;
  max-width: 250px;
  min-height: 34px;
  max-height: 40px;
  padding: 0.4rem 0.95rem;
  background-color: #eff6ff;
  border: 1px solid #93c5fd;
  color: #1d4ed8 !important;
  font-size: 0.87rem;
}
.btn.btn-med-info:hover { background-color: #dbeafe; }

/* Rojo: salir / denegar (compacto y bien visible sobre la cabecera) */
.btn.btn-med-danger {
  min-width: 78px;
  max-width: 115px;
  min-height: 30px;
  max-height: 36px;
  padding: 0.25rem 0.8rem;
  background-color: #fff1f2;
  border: 1px solid #fecdd3;
  color: #b91c1c !important;
  font-size: 0.84rem;
}
.btn.btn-med-danger:hover {
  background-color: #dc2626;
  border-color: #dc2626;
  color: #ffffff !important;
}
"

ui <- page_fluid(
  theme = bs_theme(version = 5, preset = "flatly"),
  tags$head(tags$style(HTML(paste(auth_css, med_css, extra_css))),
            tags$script(HTML(extra_js))),
  uiOutput("root")
)

# ---------- 8. Servidor ---------------------------------------------
server <- function(input, output, session) {
  rv <- reactiveValues(user = NULL, tick = 0)
  note <- function(...) showNotification(..., session = session)
  
  output$root<-renderUI(if(is.null(rv$user)) auth_ui else main_ui(rv$user$role))
  output$whoami<-renderText(paste0(rv$user$nom%||%rv$user$username,"(",rv$user$role, ")"))
  
  # ---- registre / login / recuperació / termes
  start_session <- function(row) {
    rv$user <- as.list(row[, c("id", "username", "nom", "role", "terms_at")])
    if (is.na(row$terms_at))showModal(terms_modal(row$role))
  }
  observeEvent(input$rg_go, {
    if (input$rg_role == "pacient") {
      em <- tolower(trimws(input$rg_email))
      r <- q("SELECT id FROM users WHERE reg_code = ? AND reg_expires > ?",
             hash_tok(input$rg_reg), as.numeric(Sys.time()))
      if (nrow(r) != 1) return(note("Codi incorrecte o caducat.", type = "error"))
      if (!valid_email(em)) return(note("Correu no vàlid.", type = "error"))
      if (nrow(q("SELECT 1 FROM users WHERE email = ?", em)) > 0) return(note("Aquest correu ja existeix.", type = "error"))
      if (nchar(input$rg_pw) < 8 || input$rg_pw != input$rg_pw2)
        return(note("Contrasenya de 8 caràcters o més, repetida igual.", type = "error"))
      ex("UPDATE users SET email = ?, pw = ?, reg_code = NULL WHERE id = ?", em, password_store(input$rg_pw), r$id)
      u <- q("SELECT * FROM users WHERE id = ?", r$id)
      start_session(u); create_session(u$id)
      return()
    }
    u <- trimws(input$rg_user);em<-tolower(trimws(input$rg_email)); nom <- trimws(input$rg_nom)
    role <- input$rg_role
    if (!role %in% c("sanitari", "investigador")) return(note("Els pacients no poden crear el compte: el crea el seu sanitari.", type = "error"))
    if (!nzchar(nom)) return(note("Indica el teu nom.", type = "error"))
    if (nchar(u) < 3 || !grepl("^[A-Za-z0-9_.-]+$", u))
      return(note("Usuari: ≥3 caràcters (lletres, números, . _ -).", type = "error"))
    if (!valid_email(em)) return(note("Correu electrònic no vàlid.", type = "error"))
    if (nchar(input$rg_pw) < 8) return(note("La contrasenya ha de tenir ≥8 caràcters.", type = "error"))
    if (!identical(input$rg_pw,input$rg_pw2)) return(note("Les contrasenyes no coincideixen.", type = "error"))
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
       u, em, nom, password_store(input$rg_pw),role,trimws(input$rg_colegiat %||% ""))
    nou <- q("SELECT * FROM users WHERE username = ?", u)
    start_session(nou); create_session(nou$id)
  })
  observeEvent(input$li_go, {
    id <- trimws(input$li_user)
    r <- q("SELECT * FROM users WHERE username = ? OR email = ?", id, tolower(id))
    if (nrow(r) == 1 && !is.na(r$pw) && password_verify(r$pw, input$li_pw)) {
      start_session(r); create_session(r$id)
    } else note("Usuari o contrasenya incorrectes.", type = "error")
  })
  observeEvent(input$fp_send, {
    em <- tolower(trimws(input$fp_email))
    r <- if (valid_email(em)) q("SELECT id FROM users WHERE email = ?", em) else data.frame()
    if (nrow(r) == 1) {
      tok <- bin2hex(random(4))
      ex("UPDATE users SET reset_hash = ?, reset_expires = ?, reset_tries = 0 WHERE id = ?",
         hash_tok(tok), as.numeric(Sys.time()) + 1800, r$id)
      send_mail(em, "AvisEM: codi per recuperar la contrasenya",
                paste0("El teu codi és: ", tok, "\nCaduca en 30 minuts. Si no l'has demanat tu, ignora aquest correu."))
    }
    note("Si el correu existeix, t'hem enviat un codi (caduca en 30 minuts).")   # mateixa resposta sempre
  })
  observeEvent(input$fp_reset, {
    em <- tolower(trimws(input$fp_email))
    r <- q("SELECT id, reset_hash, reset_expires, reset_tries FROM users WHERE email = ?", em)
    has_tok <- nrow(r) == 1 && !is.na(r$reset_hash)
    ok <- has_tok && r$reset_expires>as.numeric(Sys.time())&&r$reset_tries < 5
    if (has_tok) ex("UPDATE users SET reset_tries = reset_tries + 1 WHERE id = ?", r$id)
    if (!(ok && identical(hash_tok(input$fp_code),r$reset_hash)))
      return(note("Codi incorrecte o caducat.", type = "error"))
    if (nchar(input$fp_pw) < 8) return(note("La contrasenya ha de tenir ≥8 caràcters.", type = "error"))
    ex("UPDATE users SET pw = ?, reset_hash = NULL, reset_expires = NULL, reset_tries = 0 WHERE id = ?",
       password_store(input$fp_pw),r$id)
    ex("DELETE FROM sessions WHERE user_id = ?", r$id)
    note("Contrasenya canviada. Ja pots iniciar sessió.")
  })
  observeEvent(input$terms_ok, {
    if (!isTRUE(input$acc_terms)) return(note("Cal acceptar els termes per continuar.", type = "warning"))
    ex("UPDATE users SET terms_at = ?, share_stats = ? WHERE id = ?",
       as.character(Sys.time()),
       as.integer(rv$user$role == "pacient" && isTRUE(input$acc_share)),rv$user$id)
    rv$user$terms_at <- as.character(Sys.time()); removeModal()
  })
  observeEvent(input$logout, {
    if (!is.null(rv$th)) ex("DELETE FROM sessions WHERE token_hash = ?", rv$th)
    session$sendCustomMessage("clear_token", 1)
    rv$user <- NULL; rv$env <- NULL; rv$th <- NULL
  })
  
  # ---- pacient objectiu (el propi, o un dels assignats al sanitari)
  observe({
    req(rv$user,rv$user$role=="sanitari");rv$tick
    p <- q("SELECT u.id, u.username, u.nom FROM users u JOIN profile p ON p.user_id = u.id
    WHERE p.sanitari_id = ?", rv$user$id)
    updateSelectInput(session, "pat_sel", choices = setNames(p$id,ifelse(is.na(p$nom) | p$nom=="",p$username, p$nom)),
                      selected = isolate(input$pat_sel))   # no perdre el pacient seleccionat
  })
  target <- reactive({
    req(rv$user)
    if (rv$user$role == "sanitari") {
      req(input$pat_sel)
      ok <- q("SELECT 1 FROM profile WHERE user_id = ? AND sanitari_id = ?",
              as.integer(input$pat_sel),rv$user$id)
      req(nrow(ok) == 1)                       # un sanitari només pot veure els seus pacients
      as.integer(input$pat_sel)
    } else rv$user$id
  })
  model_r <- reactive({ rv$tick; get_model(as.integer(target())) })
  
  # ---- perfil
  # (3) Sessió de 5 hores
  create_session <- function(uid) {
    tok <- bin2hex(random(32)); rv$th <- hash_tok(tok)
    ex("INSERT INTO sessions VALUES (?,?,?)", rv$th, uid, as.numeric(Sys.time()) + 5 * 3600)
    session$sendCustomMessage("save_token", tok)
  }
  observeEvent(input$saved_token, {
    req(nzchar(input$saved_token))
    h <- hash_tok(input$saved_token)
    r <- q("SELECT u.* FROM sessions s JOIN users u ON u.id = s.user_id WHERE s.token_hash = ? AND s.expires > ?",
           h, as.numeric(Sys.time()))
    if (nrow(r) == 1) { rv$th <- h; start_session(r) }
    else session$sendCustomMessage("clear_token", 1)
  })
  # (1, 2) Nou pacient: només nom i usuari
  observeEvent(input$new_pat, showModal(modalDialog(title = "Nou pacient",
    textInput("np_nom", "Nom i cognoms"), textInput("np_user", "Nom d'usuari"),
    footer = tagList(modalButton("Tanca"), actionButton("np_go", "Genera el codi")))))
  observeEvent(input$np_go, {
    req(rv$user$role == "sanitari")
    u <- trimws(input$np_user); nom <- trimws(input$np_nom)
    if (!nzchar(nom) || !grepl("^[A-Za-z0-9_.-]{3,}$", u)) return(note("Revisa el nom i l'usuari.", type = "error"))
    if (nrow(q("SELECT 1 FROM users WHERE username = ?", u)) > 0) return(note("Aquest usuari ja existeix.", type = "error"))
    code <- toupper(bin2hex(random(4)))
    ex("INSERT INTO users (username, nom, role, reg_code, reg_expires) VALUES (?,?,'pacient',?,?)",
       u, nom, hash_tok(code), as.numeric(Sys.time()) + 7 * 86400)
    ex("INSERT INTO profile (user_id, sanitari_id) VALUES (?,?)",
       q("SELECT id FROM users WHERE username = ?", u)$id, rv$user$id)
    rv$tick <- rv$tick + 1
    showModal(modalDialog(title = "Codi de registre", h2(code),
      p("Dona'l al pacient. Caduca en 7 dies i només es mostra ara.")))
  })
  # (7) Perfil clínic i localització
  observeEvent(input$edit_pat, {
    p <- q("SELECT * FROM profile WHERE user_id = ?", target())
    showModal(modalDialog(title = "Perfil clínic",
      numericInput("altura", "Altura (cm)", p$altura), numericInput("pes", "Pes (kg)", p$pes),
      numericInput("edat", "Edat", p$edat),
      selectInput("sexe", "Sexe biològic", c("Femení", "Masculí", "Intersex / altre"), p$sexe),
      textInput("localitat", "Localitat (només la ciutat)", p$localitat %||% ""),
      selectInput("tipus_em", "Tipus d'EM", c("Desconegut", "EMRR", "EMPS", "EMPP"), p$tipus_em),
      numericInput("anys_dx", "Anys des del diagnòstic", p$anys_dx),
      selectInput("genetica", "HLA-DRB1*15:01", c("Desconeguda", "Sí", "No"), p$genetica),
      checkboxInput("sens_calor", "Sensible a la calor", !identical(as.integer(p$sens_calor), 0L)),
      textAreaInput("antecedents", "Antecedents", p$antecedents %||% ""),
      footer = tagList(modalButton("Tanca"), actionButton("save_prof", "Desa"))))
  })
  observeEvent(input$save_prof, {
    g <- geocode(trimws(sub(",.*", "", input$localitat)))
    ex("UPDATE profile SET altura=?, pes=?, edat=?, sexe=?, localitat=?, lat=?, lon=?, pais=?, tipus_em=?,
        anys_dx=?, genetica=?, sens_calor=?, antecedents=? WHERE user_id=?",
       input$altura, input$pes, as.integer(input$edat), input$sexe, input$localitat,
       g$lat %||% NA_real_, g$lon %||% NA_real_, g$pais %||% NA_character_, input$tipus_em,
       as.integer(input$anys_dx), input$genetica, as.integer(input$sens_calor), input$antecedents, target())
    rv$tick <- rv$tick + 1; removeModal()
    if (is.null(g)) note("Perfil desat, però no s'ha trobat la localitat.", type = "warning")
  })

  observeEvent(input$open_profile, {
    pf <- q("SELECT p.*, u.nom AS sanitari FROM profile p LEFT JOIN users u ON u.id = p.sanitari_id
WHERE p.user_id = ?", rv$user$id)
    camps <- list(
      "IMC" = if (isTRUE(pf$altura > 0 && pf$pes > 0)) round(pf$pes / (pf$altura / 100)^2, 1) else "—",
      "Latitud" = pf$lat, "Longitud" = pf$lon,
      "Altura (cm)" = pf$altura,"Edat (anys)"=pf$edat, "Sexe biològic" = pf$sexe,
      "Pes (kg)" = pf$pes,"Localitat habitual"=pf$localitat, "Tipus d'EM" = pf$tipus_em,
      "Anys des del diagnòstic" = pf$anys_dx,"Predisposició genètica"=pf$genetica,
      "Empitjora amb la calor" = if (isTRUE(pf$sens_calor == 1)) "Sí" else "No",
      "Antecedents mèdics" = pf$antecedents,"Sanitari de referència"=pf$sanitari
    )
    showModal(modalDialog(
      title = "El meu perfil", easyClose = TRUE, footer = modalButton("Tanca"),
      if (nrow(pf) == 0) {
        p("El teu sanitari encara no ha omplert el perfil.")
      } else {
        tags$table(
          class = "table table-sm",
          tags$tbody(lapply(names(camps),function(k)tags$tr(tags$th(k),tags$td(camps[[k]] %||% "—"))))
        )
      }
    ))
  })
  sens_calor <- reactive({
    rv$tick
    v <- q("SELECT sens_calor FROM profile WHERE user_id = ?", rv$user$id)$sens_calor
    if (length(v)) v else 0
  })
  user_loc <- function() q("SELECT lat, lon FROM profile WHERE user_id = ?", rv$user$id)
  
  # ---- ambient
  observeEvent(input$get_env, {
    p <- user_loc()
    if (isTRUE(input$canvi_loc)&&nzchar(trimws(input$nova_localitat %||% ""))) {
      g <- geocode(trimws(input$nova_localitat))
      if (is.null(g)) return(note("No s'ha trobat la nova localitat.", type = "warning"))
      p <- data.frame(lat = g$lat,lon=g$lon)
    }
    if (nrow(p) == 0 || is.na(p$lat)) return(note("El teu perfil no té una localitat vàlida. Demana-ho al teu sanitari.", type = "warning"))
    e <- fetch_env(p$lat,p$lon)
    if (is.null(e)) return(note("No s'ha pogut obtenir el temps.", type = "error"))
    rv$env <- list(date = TODAY(), tmax = e$tmax, tmin = e$tmin, sol = e$sol)
    updateNumericInput(session, "temp_in", value = e$temp)
    updateNumericInput(session, "hum_in", value = e$hum)
    updateNumericInput(session, "pres_in", value = e$pres)
    if (!is.na(e$pm25))updateNumericInput(session,"pmin",value=e$pm25)
  })
  observeEvent(input$get_env_d, {
    p <- user_loc()
    if (isTRUE(input$canvi_d)&&nzchar(trimws(input$nova_localitat_d %||% ""))) {
      g <- geocode(trimws(input$nova_localitat_d))
      if (is.null(g)) return(note("No s'ha trobat la nova localitat.", type = "warning"))
      p <- data.frame(lat = g$lat,lon=g$lon)
    }
    if (nrow(p) == 0 || is.na(p$lat)) return(note("El teu perfil no té una localitat vàlida. Demana-ho al teu sanitari.", type = "warning"))
    e <- fetch_env_tomorrow(p$lat,p$lon)
    if (is.null(e)) return(note("No s'ha pogut obtenir la previsió.", type = "error"))
    updateNumericInput(session, "tmin_d", value = round(e$tmin, 1))
    updateNumericInput(session, "temp_d", value = round(e$temp, 1))
    updateNumericInput(session, "hum_d", value = round(e$hum))
    if (!is.na(e$pm25))updateNumericInput(session,"pm_d",value=round(e$pm25, 1))
  })
  
  observeEvent(list(input$canvi_loc, input$nova_localitat), rv$env <- NULL, ignoreInit = TRUE)
  output$sol_txt <- renderUI(p(if (is.null(rv$env)) "Llum solar: prem «Obté ambient actual»."
                               else sprintf("Llum solar avui: %s %% de les hores de dia", rv$env$sol)))
  dif_avui <- function() {
    e <- rv$env; t <- input$temp_in
    if (is.null(e) || !isTruthy(t)) 0 else max(e$tmax - t, t - e$tmin, 0)
  }
  # ---- predicció instantània (avui)
  cur_x <- reactive({
    req(rv$user,input$son, input$estres)
    iv <- inf_vals(input$infeccions,input$sev_refredat, input$febre_temp,input$sev_infeccio)
    make_x(input$son,input$estres, input$activitat%||%30,input$cigarretes %||% 0,
           iv$refredat,iv$febre, iv$infeccio,isTRUE(input$canvi_loc),
           dif_avui(),input$hum_in %||% 50, input$pm_in %||% 10, sens_calor())
  })
  output$pred_box <- renderUI({
    pr <- predict_mod(model_r(), cur_x())
    col <- if (pr$mu<3.5)"#2e8b57" else if (pr$mu < 6.5) "#e0a800" else "#c0392b"
    lab <- if (pr$mu<3.5)"Dia previsiblement bo" else if (pr$mu < 6.5) "Malestar moderat" else "Malestar alt"
    tagList(
      div(style = sprintf("font-size:3rem;font-weight:700;color:%s", col), sprintf("%s %.1f / 10", sev_emoji(pr$mu),pr$mu)),
      p(lab, sprintf("(interval ~ ±%.1f)", 1.28 * pr$sd)),
      span(class = "badge text-bg-secondary",
           if (model_r()$n==0)"Model inicial per defecte" else sprintf("Model personalitzat (%d registres)",model_r()$n)),
      p(class = "text-muted small mt-2",
        "Model inicial amb coeficients orientatius, pendents d'ancorar amb dades obertes (BRAINTEASER, mSense)."))
  })
  
  # ---- enquesta d'exactitud (si ahir vam fer una predicció per a avui)
  output$survey_ui <- renderUI({
    rv$tick; req(rv$user)
    f <- q("SELECT pred_cal FROM forecasts WHERE user_id=? AND target_date=? AND direccio IS NULL",
           rv$user$id, as.character(TODAY()))
    if (nrow(f) == 0) return(NULL)
    card(card_header("Enquesta sobre la predicció d'ahir"),
      p(sprintf("Ahir vam preveure %.1f/10. Respon i desa el registre d'avui.", f$pred_cal)),
      radioButtons("sv_dir", "La predicció era…", selected = character(0), choices = c(
        "Massa baixa (et sents 3 punts o més per sobre)" = -2,
        "Baixa (entre 1 i 3 punts per sobre)" = -1,
        "Exacta (menys d'1 punt de diferència)" = 0,
        "Alta (entre 1 i 3 punts per sota)" = 1,
        "Massa alta (3 punts o més per sota)" = 2)),
      radioButtons("sv_canvi", "Ha canviat alguna cosa del que vas planificar?", c("No" = 0, "Sí" = 1), inline = TRUE),
      conditionalPanel("input.sv_canvi == '1'",
        checkboxGroupInput("sv_que", "Què ha canviat?",
          c("Son", "Estrès", "Activitat", "Tabac", "Malaltia", "Localitat", "Altres"))))
  })
  observeEvent(input$save_daily, {
    if (is.null(rv$env) || rv$env$date != TODAY())
      return(note("Abans de desar, prem el botó «Obté ambient actual».", type = "warning"))
    if (isTRUE(input$canvi_loc)&&!nzchar(trimws(input$nova_localitat %||% "")))
      return(note("Indica la nova localitat.", type = "warning"))
    uid <- rv$user$id; d <- as.character(TODAY()); x <- cur_x()
    iv <- inf_vals(input$infeccions,input$sev_refredat, input$febre_temp,input$sev_infeccio)
    existed <- nrow(q("SELECT 1 FROM daily WHERE user_id = ? AND data = ?", uid, d)) > 0
    pr <- predict_mod(get_model(uid), x)$mu
    ex("INSERT INTO daily (user_id,data,son,estres,activitat,cigarretes,refredat,febre_temp,
        infeccio,canvi_loc,nova_localitat,temp,humitat,pm25,pred,reportat) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)
        ON CONFLICT (user_id, data) DO UPDATE SET son = EXCLUDED.son, estres = EXCLUDED.estres,
          activitat = EXCLUDED.activitat, cigarretes = EXCLUDED.cigarretes, refredat = EXCLUDED.refredat,
          febre_temp = EXCLUDED.febre_temp, infeccio = EXCLUDED.infeccio, canvi_loc = EXCLUDED.canvi_loc,
          nova_localitat = EXCLUDED.nova_localitat, temp = EXCLUDED.temp, humitat = EXCLUDED.humitat, pm25 = EXCLUDED.pm25,
          pred = EXCLUDED.pred, reportat = EXCLUDED.reportat",
       uid, d, input$son,input$estres, input$activitat%||%30,input$cigarretes %||% 0,
       as.integer(iv$refredat),iv$febre, as.integer(iv$infeccio),as.integer(isTRUE(input$canvi_loc)),
       if (isTRUE(input$canvi_loc))trimws(input$nova_localitat) else NA_character_,
       input$temp_in%||%20,input$hum_in %||% 50, input$pm_in%||%10,pr,input$reportat)
    if (!existed) update_model(uid, x, input$reportat)       # no comptem dues vegades el mateix dia
    ex("UPDATE daily SET tmax=?, tmin=?, sol_pct=?, toca_sol=? WHERE user_id=? AND data=?",
       rv$env$tmax, rv$env$tmin, rv$env$sol, as.integer(input$toca_sol), uid, d)

    ex("UPDATE forecasts SET reportat=? WHERE user_id=? AND target_date=?", input$reportat, uid, d)
    if (length(input$sv_dir))
      ex("UPDATE forecasts SET direccio=?, canvi_plan=?, canvi_detall=? WHERE user_id=? AND target_date=?",
         as.integer(input$sv_dir), as.integer(input$sv_canvi), paste(input$sv_que, collapse = ", "), uid, d)
    rv$tick<-rv$tick + 1
    note("Registre desat. El model s'ha actualitzat.")
  })
  
  # ---- predicció per a demà
  x_tomorrow <- reactive({
    req(rv$user,input$son_d, input$estres_d)
    iv <- if (isTRUE(input$cont_malalt))inf_vals(input$infeccions, input$sev_refredat,input$febre_temp, input$sev_infeccio)
    else list(refredat = 0, febre = NA_real_, infeccio = 0)
    make_x(input$son_d,input$estres_d, input$act_d%||%30,input$cig_d %||% 0,
           iv$refredat,iv$febre, iv$infeccio,isTRUE(input$canvi_d),
           max((input$temp_d %||% 22) - (input$tmin_d %||% 15), 0),input$hum_d %||% 50, input$pm_d %||% 10, sens_calor())
  })
  fc <- reactive({ rv$tick;forecast_for(rv$user$id, x_tomorrow()) })
  output$fc_box <- renderUI({
    f <- fc()
    col <- if (f$mu<3.5)"#2e8b57" else if (f$mu < 6.5) "#e0a800" else "#c0392b"
    tagList(
      p(strong(format(TODAY() + 1, "%d/%m/%Y"))),
      div(style = sprintf("font-size:3rem;font-weight:700;color:%s", col), sprintf("%s %.1f / 10", sev_emoji(f$mu),f$mu)),
      p(sprintf("interval ~ %.1f – %.1f", max(0, f$mu-1.28*f$sd), min(10, f$mu+1.28*f$sd))),
      if (f$ci$n > 0) p(class = "text-muted small",
                      sprintf("Calibrada amb %d prediccions anteriors (correcció %+.2f punts).", f$ci$n, f$ci$bias))
      else p(class = "text-muted small", "Encara sense calibratge: respon l'enquesta d'exactitud els dies vinents."))
  })
  observeEvent(input$save_fc, {
    if (isTRUE(input$canvi_d)&&!nzchar(trimws(input$nova_localitat_d %||% "")))
      return(note("Indica la nova localitat.", type = "warning"))
    f <- fc()
    ex("INSERT INTO forecasts (user_id, target_date, pred_raw, pred_cal, sd) VALUES (?,?,?,?,?)
        ON CONFLICT (user_id, target_date) DO UPDATE SET pred_raw = EXCLUDED.pred_raw,
          pred_cal = EXCLUDED.pred_cal, sd = EXCLUDED.sd,
          reportat = NULL, rating = NULL, direccio = NULL, canvi_plan = NULL, canvi_detall = NULL",
       rv$user$id, as.character(TODAY() + 1), f$raw,f$mu, f$sd)
    note("Predicció desada. Demà et preguntarem com d'encertada ha estat.")
  })
  
  # ---- despeses
  exp_r <- reactive({ rv$tick; q("SELECT data, categoria, quantitat, nota FROM expenses WHERE user_id = ? ORDER BY data DESC", as.integer(target())) })
  observeEvent(input$e_add, {
    req(input$e_q > 0)
    ex("INSERT INTO expenses (user_id, data, categoria, quantitat, nota) VALUES (?,?,?,?,?)",
       rv$user$id, as.character(input$e_data),input$e_cat, input$e_q,input$e_nota)
    rv$tick<-rv$tick + 1
  })
  output$t_exp <- renderDT(datatable(exp_r(), rownames = FALSE, options = list(pageLength = 6)))
  output$e_forecast <- renderUI({
    rv$tick;f<-expense_forecast(rv$user$id)
    if (is.null(f)) p("Encara no hi ha despeses registrades.")
    else tagList(h4(sprintf("Despesa prevista el mes vinent: %.0f €", f$valor)),em(f$metode))
  })
  
  # ---- comentaris clínics
  observeEvent(input$note_add, {
    pid <- target(); req(nzchar(trimws(input$note_txt)))
    ex("INSERT INTO notes (patient_id, author_id, data, text, visible) VALUES (?,?,?,?,?)",
       pid, rv$user$id, as.character(Sys.time()), trimws(input$note_txt),as.integer(isTRUE(input$note_vis)))
    updateTextAreaInput(session, "note_txt", value = ""); rv$tick<-rv$tick + 1
  })
  output$t_notes <- renderDT({
    rv$tick
    datatable(q("SELECT n.data, u.nom AS autor, n.text AS comentari,
                        CASE n.visible WHEN 1 THEN 'sí' ELSE 'no' END AS visible_pacient
                 FROM notes n JOIN users u ON u.id = n.author_id
                 WHERE n.patient_id = ? ORDER BY n.data DESC, n.id DESC", target()),
              rownames = FALSE, selection = "single", options = list(pageLength = 6))
  })
  observeEvent(input$note_del, {
    fila <- input$t_notes_rows_selected
    if (length(fila) != 1) return(note("Selecciona un comentari de la taula.", type = "warning"))
    ids <- q("SELECT id FROM notes WHERE patient_id = ? ORDER BY data DESC, id DESC", target())$id
    n <- ex("DELETE FROM notes WHERE id = ? AND patient_id = ? AND author_id = ?", ids[fila], target(), rv$user$id)
    rv$tick<-rv$tick + 1
    if (n > 0) note("Comentari eliminat.") else note("Només pots eliminar els comentaris que has escrit tu.", type = "warning")
  })
  output$t_my_notes <- renderDT({
    rv$tick
    datatable(q("SELECT n.data, u.nom AS sanitari, n.text AS comentari
                 FROM notes n JOIN users u ON u.id = n.author_id
                 WHERE n.patient_id = ? AND n.visible = 1 ORDER BY n.data DESC", rv$user$id),
              rownames = FALSE, options = list(pageLength = 6))
  })
  output$badge_notes <- renderUI({
    req(rv$user);rv$tick; invalidateLater(30000, session)
    n <- q("SELECT COUNT(*) AS n FROM notes WHERE patient_id = ? AND visible = 1 AND seen = 0", rv$user$id)$n
    if (n > 0) span(class = "badge text-bg-danger ms-1", n)
  })
  observeEvent(input$tabs_pacient, {
    req(input$tabs_pacient == "notes")
    ex("UPDATE notes SET seen = 1 WHERE patient_id = ? AND visible = 1", rv$user$id)
    rv$tick<-rv$tick + 1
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
      value_box("Malestar mitjà", sprintf("%s %.1f", sev_emoji(mean(d$reportat)),mean(d$reportat)), theme = "primary"),
      value_box("Dies amb malestar ≥ 7", sprintf("%.0f %%", 100 * mean(d$reportat >= 7)), theme = "danger"),
      value_box("Tendència (per mes)", if (is.na(tend)) "—" else sprintf("%+.1f", tend), theme = "secondary"),
      value_box("Registres", nrow(d), theme = "info"))
  })
  output$p_time <- plot_segur("Encara no hi ha prou registres.", function() {
    d <- daily_r(); validate(need(nrow(d) >= 2, "Calen almenys 2 registres."))
    ggplot(d, aes(data)) +
      annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0,   ymax = 3.5, fill = COL$good_bg, alpha = .6) +
      annotate("rect", xmin = -Inf, xmax = Inf, ymin = 3.5, ymax = 6.5, fill = COL$mid_bg,  alpha = .6) +
      annotate("rect", xmin = -Inf, xmax = Inf, ymin = 6.5, ymax = 10,  fill = COL$bad_bg,  alpha = .6) +
      geom_line(aes(y = pred, colour = "Previst", linetype = "Previst"), linewidth = .8) +
      geom_line(aes(y = reportat, colour = "Reportat", linetype = "Reportat"), linewidth = 1.1) +
      geom_point(aes(y = reportat, colour = "Reportat"), size = 2) +
      scale_colour_manual(values = c(Reportat = COL$brand,Previst=COL$muted)) +
      scale_linetype_manual(values = c(Reportat = "solid", Previst = "22")) +
      scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
      scale_x_date(date_labels = "%d/%m") +
      labs(x = NULL, y = "Malestar (0-10)", colour = NULL, linetype = NULL) +
      theme_ms(13)
  })
  
  output$p_drivers <- renderPlot({
    m <- model_r()$m[-1]
    df <- data.frame(f = FEATS[-1], pers = m, def = BETA0[-1]) |>
      mutate(dir = ifelse(pers > 0, "Empitjora", "Ajuda"))
    ggplot(df, aes(reorder(f, pers), pers, fill = dir)) +
      geom_hline(yintercept = 0, colour = COL$muted) +
      geom_col(width = .65) +
      geom_point(aes(y = def, shape = "Valor inicial"), colour = COL$ink, size = 2.5) +
      scale_fill_manual(values = c(Empitjora = COL$worse,Ajuda=COL$better)) +
      scale_shape_manual(values = 18) +
      coord_flip() +
      labs(x = NULL, y = "Efecte sobre el malestar (punts per unitat)", fill = NULL, shape = NULL) +
      theme_ms(12) +
      theme(panel.grid.major.x = element_line(colour = COL$grid), panel.grid.major.y = element_blank())
  })
  
  output$p_cal <- renderPlot({
    d <- daily_r(); validate(need(nrow(d) >= 7, "Calen almenys 7 registres."))
    d <- d |> mutate(
      setm = as.Date(cut(data, "week", start.on.monday = TRUE)),
      dia  = factor(format(data, "%u"), levels = 7:1,
                    labels = c("Dg", "Ds", "Dv", "Dj", "Dc", "Dt", "Dl")))
    ggplot(d, aes(setm, dia, fill = reportat)) +
      geom_tile(width = 6, height = .9, colour = "white") +
      scale_fill_gradientn(colours = c("#FFF7E6", "#FDC470", "#E8710A", "#B42318"),
                           limits = c(0, 10), name = "Malestar") +
      scale_x_date(date_labels = "%d/%m") +
      labs(x = "Setmana (dilluns)", y = NULL) +
      theme_ms(12) + theme(panel.grid = element_blank())
  })
  
  output$p_factors <- plot_segur("Calen més registres i més variats.", function() {
    d <- daily_r(); validate(need(nrow(d) >= 5, "Calen almenys 5 registres."))
    d <- d |>
      select(reportat, `Son (h)` = son, `Estrès` = estres,
             `Activitat (min)` = activitat, `Temp. (°C)` = temp) |>
      pivot_longer(-reportat) |>
      filter(!is.na(value), !is.na(reportat)) |>
      group_by(name) |>
      filter(n_distinct(value) > 1) |>
      ungroup()
    validate(need(nrow(d) > 0, "Els factors no varien prou entre registres."))
    ggplot(d, aes(value, reportat)) +
      geom_point(colour = COL$brand, alpha = .45, size = 1.8) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = COL$worse, linewidth = 1) +
      facet_wrap(~name, scales = "free_x", nrow = 1) +
      labs(x = NULL, y = "Malestar") + theme_ms(11)
  })
  
  output$p_exp <- plot_segur("Encara no hi ha despeses.", function() {
    e <- exp_r(); validate(need(nrow(e) > 0, "Sense despeses registrades."))
    e |> mutate(mes = substr(data, 1, 7)) |>
      ggplot(aes(mes, quantitat, fill = categoria)) +
      geom_col(width = .7) +
      scale_fill_manual(values = setNames(CAT_PAL, CATS)) +
      scale_y_continuous(labels = scales::label_number(suffix = " €")) +
      labs(x = NULL, y = NULL, fill = NULL) + theme_ms(12)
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
    p(sprintf("Prediccions avaluades: %d · error absolut mitjà: %.1f punts · biaix corregit: %+.2f",
              ci$n, ci$mae, ci$bias))
  })
  output$t_daily <- renderDT({
    d <- daily_r() |> arrange(desc(data)) |> head(30) |>
      select(data, son, estres, activitat, cigarretes, temp, humitat, pm25, pred, reportat)
    datatable(d, rownames = FALSE, options = list(pageLength = 7)) |> formatRound(c("pred", "reportat"), 1)
  })
  
  # ---- investigadors: dataset pseudonimitzat (només pacients que han acceptat compartir)
  is_res <- function() req(rv$user,rv$user$role == "investigador")
  rs_all <- reactive({
    is_res(); rv$tick
    d <- q("SELECT u.id AS uid, p.sexe, p.edat, p.altura, p.pes, p.tipus_em, p.anys_dx, p.genetica,
                   d.data, d.son, d.estres, d.activitat, d.cigarretes, d.refredat, d.febre_temp,
                   d.infeccio, d.canvi_loc, d.temp, d.humitat, d.pm25, d.pred, d.reportat
            FROM daily d JOIN users u ON u.id = d.user_id LEFT JOIN profile p ON p.user_id = u.id
            WHERE u.share_stats = 1 AND u.role = 'pacient'")
    if (nrow(d) == 0) return(d)
    salt <- Sys.getenv("MSAPP_SALT", "dev-salt")
    d$pid<-vapply(d$uid, function(i) paste0("P", substr(bin2hex(hash(charToRaw(paste0(salt, i)))), 1, 8)), character(1))
    d$edat_banda<-cut(d$edat, c(0, 18, 30, 40, 50, 60, 70, 120), right = FALSE,
                    labels = c("<18", "18-29", "30-39", "40-49", "50-59", "60-69", "70+"))
    d$imc<-round(d$pes / (d$altura / 100)^2, 1)
    d$febre_graus<-pmax(ifelse(is.na(d$febre_temp), 37, d$febre_temp) - 37, 0)
    d$data<-as.Date(d$data)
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
    if (length(input$rs_sexe))d<-d|>filter(sexe%in%input$rs_sexe)
    if (length(input$rs_em))  d<-d|>filter(tipus_em%in%input$rs_em)
    d
  })
  output$rs_kpis <- renderUI({
    d <- rs_f(); if (nrow(d) == 0) return(p("Cap pacient ha compartit dades encara."))
    layout_columns(
      value_box("Pacients", length(unique(d$pid)), theme = "primary"),
      value_box("Registres", nrow(d), theme = "info"),
      value_box("Malestar mitjà", sprintf("%.2f", mean(d$reportat, na.rm = TRUE)), theme = "secondary"),
      value_box("Error abs. model", sprintf("%.2f", mean(abs(d$reportat-d$pred), na.rm = TRUE)), theme = "danger"))
  })
  output$rs_table <- renderDT(datatable(rs_f(), rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE)))
  output$dl_csv <- downloadHandler(
    filename = function() paste0("msapp_dataset_", TODAY(), ".csv"),
    content = function(file) { is_res(); write.csv(rs_f(), file, row.names = FALSE) })
  output$rs_plot_out <- plot_segur("Encara no hi ha prou dades de pacients.", function() {
    is_res(); d <- rs_f(); validate(need(nrow(d) > 0, "Sense dades compartides."))
    th <- theme_ms(13)
    switch(input$rs_plot,
           sexe = ggplot(d, aes(sexe, reportat)) +
             geom_jitter(width = .15, alpha = .25, colour = COL$brand) +
             geom_boxplot(fill = NA, colour = COL$ink, outlier.shape = NA, width = .5) +
             labs(x = "Sexe biològic", y = "Malestar") + th,
           temp = ggplot(d, aes(temp, reportat)) + geom_point(alpha = .35, colour = COL$brand) +
             geom_smooth(method = "lm", formula = y ~ x, colour = COL$worse,fill=COL$worse, alpha = .15) +
             labs(x = "Temperatura (°C)", y = "Malestar") + th,
           son = ggplot(d, aes(son, reportat)) + geom_point(alpha = .35, colour = COL$brand) +
             geom_smooth(method = "lm", formula = y ~ x, colour = COL$worse,fill=COL$worse, alpha = .15) +
             labs(x = "Hores de son", y = "Malestar") + th,
           em = ggplot(d, aes(tipus_em, reportat)) +
             geom_jitter(width = .15, alpha = .25, colour = COL$brand) +
             geom_boxplot(fill = NA, colour = COL$ink, outlier.shape = NA, width = .5) +
             labs(x = "Tipus d'EM", y = "Malestar") + th,
           calib = ggplot(d, aes(pred, reportat)) + geom_point(alpha = .35, colour = COL$brand) +
             geom_abline(linetype = "dashed", colour = COL$muted) +
             coord_equal(xlim = c(0, 10), ylim = c(0, 10)) + labs(x = "Previst", y = "Reportat") + th,
           cor = {
             cm <- suppressWarnings(cor(select(d, where(is.numeric)), use = "pairwise.complete.obs"))
             ggplot(as.data.frame(as.table(cm)), aes(Var1, Var2, fill = Freq)) +
               geom_tile(colour = "white") +
               geom_text(aes(label = sprintf("%.1f", Freq)), size = 3, na.rm = TRUE) +
               scale_fill_gradient2(low = COL$better,mid="white",high=COL$worse, limits = c(-1, 1)) +
               labs(x = NULL, y = NULL, fill = "r") + th +
               theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
           })
  })
  rs_fit <- reactive({
    is_res(); d <- rs_f(); req(nrow(d) > 0, length(input$rs_pred) > 0)
    d <- na.omit(d[, c("reportat", "pid", input$rs_pred)])
    validate(need(nrow(d) > 10, "Calen més registres per ajustar el model."))
    preds <- input$rs_pred[vapply(input$rs_pred, function(v) length(unique(d[[v]])) > 1, logical(1))]
    validate(need(length(preds) > 0, "Les variables seleccionades no varien entre registres."))
    if (requireNamespace("lme4", quietly = TRUE) && length(unique(d$pid)) >= 3) {
      list(m = lme4::lmer(reformulate(c(preds, "(1 | pid)"), "reportat"), data = d),
           txt = sprintf("Model mixt (lme4), %d registres, %d pacients", nrow(d), length(unique(d$pid))))
    } else {
      list(m = lm(reformulate(preds, "reportat"), data = d),
           txt = sprintf("Regressió lineal, %d registres (sense efecte pacient)", nrow(d)))
    }
  })
  output$rs_method <- renderText(segur("Calen més pacients i registres per fer l'anàlisi.",
                                       function() rs_fit()$txt))
  output$rs_coefs <- dt_segur("Calen més pacients i registres per fer l'anàlisi.", function() {
    cf <- as.data.frame(coef(summary(rs_fit()$m)));cf$terme <- rownames(cf)
    datatable(cf[, c("terme", setdiff(names(cf), "terme"))], rownames = FALSE, options = list(dom = "t")) |>
      formatRound(setdiff(names(cf), "terme"), 3)
  })
  
  sim_beta <- reactive({
    is_res()
    if (input$sim_model == "combinat") prior_mean()
    else if (input$sim_model == "entrenat") { validate(need(rv$sim, "Primer executa la simulació del bloc 3.")); rv$sim$m }
    else BETA0
  })
  sim_args <- reactive({
    is_res(); req(input$sim_son,input$sim_estres)
    list(
      son = input$sim_son,estres=input$sim_estres, activitat = input$sim_act %||% 30,
      cigarretes = input$sim_cig%||%0,refredat=input$sim_ref, febre_temp = input$sim_feb %||% 37,
      infeccio = input$sim_inf,canvi_loc=isTRUE(input$sim_loc), temp = input$sim_temp %||% 20,
      humitat = input$sim_hum%||%50,pm25=input$sim_pm %||% 10, sens_calor = isTRUE(input$sim_calor)
    )
  })
  sim_prior <- function(beta) list(m = beta, P = diag(P0, length(beta)), s2 = SIGMA2)
  output$sim_pred <- renderUI({
    pr <- predict_mod(if (input$sim_model == "entrenat") { sim_beta(); rv$sim } else sim_prior(sim_beta()), do.call(make_x, sim_args()))
    div(
      div(style = sprintf("font-size:2.6rem;font-weight:700;color:%s", sev_col(pr$mu)),
          sprintf("%s %.1f / 10", sev_emoji(pr$mu),pr$mu)),
      p(sprintf("interval ~ ±%.1f (pacient nou, sense registres)", 1.28 * pr$sd))
    )
  })
  output$sim_curve <- renderPlot({
    is_res(); req(input$sim_var)
    rangs <- list(son = c(0, 12), estres = c(0, 10), activitat = c(0, 120), cigarretes = c(0, 40),
                  temp = c(0, 40), humitat = c(0, 100), pm25 = c(0, 100))
    etiq <- c(son = "Hores de son", estres = "Estrès (0-10)", activitat = "Activitat (min)",
              cigarretes = "Cigarretes", temp = "Temperatura (°C)", humitat = "Humitat (%)",
              pm25 = "PM2.5 (µg/m³)")
    xs <- seq(rangs[[input$sim_var]][1],rangs[[input$sim_var]][2], length.out = 60)
    mod <- if (input$sim_model == "entrenat") { sim_beta(); rv$sim } else sim_prior(sim_beta())
    base <- sim_args()
    d <- do.call(rbind, lapply(xs, function(v) {
      base[[input$sim_var]] <- v
      pr <- predict_mod(mod, do.call(make_x, base))
      data.frame(x = v, mu = pr$mu,lo=max(0,pr$mu - 1.28 * pr$sd),hi=min(10,pr$mu + 1.28 * pr$sd))
    }))
    ggplot(d, aes(x, mu)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = COL$brand, alpha = .15) +
      geom_line(colour = COL$brand, linewidth = 1.1) +
      scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
      labs(x = etiq[[input$sim_var]], y = "Malestar previst (0-10)") +
      theme_ms(13)
  })
  sim_train_data <- eventReactive(input$sim_run, {
    is_res()
    set.seed(input$sim_seed %||% 1)
    beta_real <- sim_beta() + rnorm(length(BETA0), 0, input$sim_desv)
    m <- sim_beta()
    P <- diag(P0, length(m))
    pred_hist <- numeric(0)
    y_hist <- numeric(0)
    res <- vector("list", input$sim_dies)
    for (i in seq_len(input$sim_dies)) {
      x <- make_x(son = min(max(rnorm(1, 7, 1), 3), 11), estres = runif(1, 0, 10),
                  activitat = max(rnorm(1, 30, 15), 0), cigarretes = 0, refredat = 0,
                  febre_temp = NA_real_, infeccio = 0, canvi_loc = FALSE,
                  temp = max(rnorm(1, 8, 3), 0), humitat = min(max(rnorm(1, 55, 15), 10), 100),
                  pm25 = max(rnorm(1, 12, 5), 0), sens_calor = TRUE)
      y <- min(max(sum(x * beta_real) + rnorm(1, 0, input$sim_soroll), 0), 10)
      k <- min(length(pred_hist), 20)
      s2 <- (2 * SIGMA2 + sum(tail((y_hist - pred_hist)^2, k))) / (2 + k)
      pr <- predict_mod(list(m = m, P = P, s2 = s2), x)
      res[[i]] <- data.frame(dia = i, ample = 1.28 * pr$sd,error=abs(y-pr$mu))
      pred_hist <- c(pred_hist, pr$mu)
      y_hist <- c(y_hist, y)
      P_old <- P
      P <- P_old + tcrossprod(x) / SIGMA2
      m <- as.numeric(solve(P, P_old %*% m + x * y / SIGMA2))
    }
    rv$sim <- list(m = m, P = P, s2 = s2)
    do.call(rbind, res)
  })
  output$sim_train <- plot_segur("No s'ha pogut fer la simulació.", function() {
    d <- sim_train_data()
    ggplot(d, aes(dia)) +
      geom_line(aes(y = error, colour = "Error absolut"), alpha = .6) +
      geom_line(aes(y = ample, colour = "Meitat de l'interval"), linewidth = 1.2) +
      scale_colour_manual(values = c("Meitat de l'interval" = COL$brand,"Error absolut"=COL$muted)) +
      labs(x = "Dies d'entrenament", y = "Punts de malestar", colour = NULL) +
      theme_ms(13)
  })
  # ---- símptomes
  observeEvent(input$sym_add, {
    req(rv$user$role == "pacient")
    txt <- paste(c(input$sym_tipus, if (nzchar(trimws(input$sym_txt))) trimws(input$sym_txt)), collapse = "; ")
    if (!nzchar(txt)) return(note("Marca un símptoma o escriu un comentari.", type = "warning"))
    ex("INSERT INTO symptoms (user_id, data, text) VALUES (?,?,?)", rv$user$id, as.character(TODAY()), txt)
    updateCheckboxGroupInput(session, "sym_tipus", selected = character(0))
    updateTextAreaInput(session, "sym_txt", value = "")
    rv$tick <- rv$tick + 1; note("Comentari desat.")
  })
  sym_tab <- function() { rv$tick
    datatable(q("SELECT data, text AS comentari FROM symptoms WHERE user_id = ? ORDER BY id DESC", target()),
              rownames = FALSE, options = list(pageLength = 5)) }
  output$t_sym <- renderDT(sym_tab())
  output$t_sym_san <- renderDT(sym_tab())

  # ---- medicació
  med_r <- reactive({ rv$tick
    q("SELECT * FROM medications WHERE patient_id = ? ORDER BY data, hora", target()) })
  observeEvent(input$m_add, {
    req(rv$user$role == "sanitari")
    f <- input$m_dates
    if (!nzchar(trimws(input$m_nom)) || anyNA(f) || f[2] < f[1] || !isTRUE(input$m_cada >= 1))
      return(note("Revisa el medicament, les dates i la repetició.", type = "error"))
    serie <- bin2hex(random(8))
    for (d in as.character(seq(f[1], f[2], by = input$m_cada)))
      ex("INSERT INTO medications (patient_id, author_id, serie, nom, dosi, data, hora) VALUES (?,?,?,?,?,?,?)",
         target(), rv$user$id, serie, trimws(input$m_nom), input$m_dosi, d, input$m_hora)
    rv$tick <- rv$tick + 1; note("Medicació programada.")
  })
  output$t_med <- renderDT(datatable(med_r()[, c("data", "hora", "nom", "dosi")], rownames = FALSE,
                                     selection = "single", options = list(pageLength = 6)))
  observeEvent(input$m_del, {
    i <- input$t_med_rows_selected
    if (length(i) != 1) return(note("Selecciona una fila.", type = "warning"))
    ex("DELETE FROM medications WHERE serie = ? AND patient_id = ?", med_r()$serie[i], target())
    rv$tick <- rv$tick + 1
  })
  mes1 <- function(d) as.Date(format(d %||% TODAY(), "%Y-%m-01"))
  output$cal_san <- renderUI(cal_medicacio(med_r(), mes1(input$m_mes)))
  output$cal_pac <- renderUI(cal_medicacio(med_r(), mes1(input$p_mes)))
  # Avís en entrar (després d'acceptar els termes)
  observeEvent(list(rv$user$id, rv$user$terms_at), {
    req(rv$user$role == "pacient", !is.na(rv$user$terms_at))
    m <- q("SELECT nom, dosi, hora FROM medications WHERE patient_id = ? AND data = ? ORDER BY hora",
           rv$user$id, as.character(TODAY()))
    if (nrow(m) > 0) showNotification(id = "avis_med", duration = NULL, type = "warning",
      tagList(strong("Avui has de prendre:"), lapply(paste(m$hora, "·", m$nom, m$dosi), div)))
  })
  observeEvent(input$logout, removeNotification("avis_med"))

  # ---- sanitari: evolució i simulació
  output$s_evol <- plot_segur("Calen almenys 2 registres d'aquest pacient.", function() {
    d <- daily_r(); validate(need(nrow(d) >= 2, "Calen almenys 2 registres d'aquest pacient."))
    ggplot(d, aes(data, reportat)) + geom_line(colour = COL$brand, linewidth = 1) +
      geom_point(colour = COL$brand) + ylim(0, 10) + labs(x = NULL, y = "Malestar reportat") + theme_ms(13)
  })
  temps_r <- reactive({
    l <- q("SELECT lat, lon FROM profile WHERE user_id = ?", target())
    if (nrow(l) == 0 || is.na(l$lat)) NULL else temps_7dies(l$lat, l$lon)
  })
  output$s_nota <- renderUI(p(class = "med-info-note",
    "Estimació orientativa, no validada clínicament. ",
    if (is.null(temps_r())) "Sense previsió del temps: s'usen valors fixos." else "Inclou la previsió del temps."))
  output$s_sim <- plot_segur("No s'ha pogut fer la simulació.", function() {
    req(input$s_son, input$s_estres)
    uid <- target(); rv$tick; w <- temps_r()
    if (is.null(w)) w <- data.frame(dif = rep(8, 7), hum = 50)
    cal <- q("SELECT sens_calor FROM profile WHERE user_id = ?", uid)$sens_calor
    sim <- function(son, est, act, cig, nom) do.call(rbind, lapply(seq_len(nrow(w)), function(i) {
      f <- forecast_for(uid, make_x(son, est, act, cig, 0, NA_real_, 0, FALSE, w$dif[i], w$hum[i], 10, cal))
      data.frame(dia = TODAY() + i, mu = f$mu, sd = f$sd, escenari = nom)
    }))
    d <- sim(input$s_son, input$s_estres, input$s_act %||% 30, input$s_cig %||% 0, "Escenari simulat")
    h <- tail(daily_r(), 14)
    if (nrow(h) > 0) d <- rbind(d, sim(mean(h$son), mean(h$estres), mean(h$activitat), mean(h$cigarretes), "Hàbits recents"))
    ggplot(d, aes(dia, mu, colour = escenari, fill = escenari)) +
      geom_ribbon(aes(ymin = pmax(mu - 1.28 * sd, 0), ymax = pmin(mu + 1.28 * sd, 10)), alpha = .12, colour = NA) +
      geom_line(linewidth = 1.1) + ylim(0, 10) + scale_x_date(date_labels = "%d/%m") +
      labs(x = NULL, y = "Malestar previst", colour = NULL, fill = NULL) + theme_ms(13)
  })

  output$preus <- renderUI({
    rv$tick; req(rv$user)
    pais <- q("SELECT pais FROM profile WHERE user_id = ?", target())$pais
    if (!file.exists("preus_locals.csv")) return(p("Encara no hi ha preus de referència."))
    x <- read.csv("preus_locals.csv")
    x <- x[x$pais %in% pais, ]
    if (nrow(x) == 0) return(p("No hi ha preus de referència per al teu país."))
    tagList(h5("Cost orientatiu al teu país"),
            tags$ul(lapply(seq_len(nrow(x)), function(i) tags$li(sprintf("%s: %.0f €", x$categoria[i], x$cost_eur[i])))))
  })
}

shinyApp(ui, server)


