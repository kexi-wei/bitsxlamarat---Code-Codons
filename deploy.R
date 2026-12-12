need <- function(x) {
  v <- Sys.getenv(x)
  if (!nzchar(v)) stop("Falta el secret / variable d'entorn: ", x, call. = FALSE)
  v
}
account <- need("SHINYAPPS_ACCOUNT")
rsconnect::setAccountInfo(name = account, token = need("SHINYAPPS_TOKEN"), secret = need("SHINYAPPS_SECRET"))

wanted <- c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD",
            "MSAPP_SALT", "MSAPP_RESEARCHER_CODE", "MSAPP_TZ",
            "MSAPP_SMTP_HOST", "MSAPP_SMTP_PORT", "MSAPP_SMTP_USER", "MSAPP_SMTP_PASS", "MSAPP_SMTP_FROM")
vars <- wanted[nzchar(Sys.getenv(wanted))]
for (v in c("PGHOST", "PGDATABASE", "PGUSER", "PGPASSWORD"))
  if (!v %in% vars) stop("Falta el secret: ", v, call. = FALSE)

app_name <- Sys.getenv("SHINYAPPS_APPNAME")
if (!nzchar(app_name)) app_name <- "ms-companion"

rsconnect::deployApp(appDir = ".", appFiles = "app.R", appName = app_name, account = account,
                     envVars = vars, forceUpdate = TRUE, launch.browser = FALSE)
