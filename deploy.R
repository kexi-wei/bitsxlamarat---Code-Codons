
need <- function(x) {
  v <- Sys.getenv(x)
  if (!nzchar(v)) {
    stop("Falta el secret / variable d'entorn: ", x, call. = FALSE)
  }
  v
}

account <- need("SHINYAPPS_ACCOUNT")

rsconnect::setAccountInfo(
  name = account,
  token = need("SHINYAPPS_TOKEN"),
  secret = need("SHINYAPPS_SECRET")
)

# Comprovar que les variables de PostgreSQL existeixen
for (v in c("PGHOST", "PGDATABASE", "PGUSER", "PGPASSWORD")) {
  need(v)
}

app_name <- Sys.getenv("SHINYAPPS_APPNAME")
if (!nzchar(app_name)) {
  app_name <- "ms-companion"
}

rsconnect::deployApp(
  appDir = ".",
  appFiles = "app.R",
  appName = app_name,
  account = account,
  forceUpdate = TRUE,
  launch.browser = FALSE
)
