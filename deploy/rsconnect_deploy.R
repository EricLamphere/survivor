# Deploy the survivor app to Posit Connect Cloud
#
# Usage
#   Locally:  Rscript deploy/rsconnect_deploy.R prod   (or dev)
#             or source() this file in RStudio (defaults to prod)
#   CI:       same command, see .github/workflows/
#
# Auth to Connect Cloud
#   - CI: set RSCONNECT_CLIENT_ID + RSCONNECT_CLIENT_SECRET (client credentials
#     from https://login.posit.cloud/identity/credentials, "Use with: Connect Cloud")
#   - Locally: if no Connect Cloud account is registered yet, a browser login
#     opens via rsconnect::connectCloudUser()
#
# Google Sheets secret
#   GCP_SERVICE_ACCOUNT_KEY_BASE64 is sent with every deploy via `envVars` and
#   stored as an encrypted secret on the Connect Cloud content. It is never
#   bundled. Locally, if the env var isn't set, it's built from
#   .secrets/gcp-service-account.json for this session only.
#
# Admin password secret
#   ADMIN_PASSWORD gates the app's Admin page. Set it in .Renviron (gitignored,
#   excluded from the bundle) or the shell before deploying, or set it once in
#   the Connect Cloud content settings. If unset here, the deploy leaves the
#   stored value alone; if unset everywhere, the Admin page stays disabled.

MIN_RSCONNECT <- "1.12.0"
CC_SERVER     <- "connect.posit.cloud"
CC_ACCOUNT    <- Sys.getenv("RSCONNECT_ACCOUNT", "ericlamphere")
# ADMIN_PASSWORD (Admin page) is sent only when set, so a deploy without it
# keeps the value already stored on the content instead of blanking it
SECRET_VARS   <- c(
    "GCP_SERVICE_ACCOUNT_KEY_BASE64",
    if (nzchar(Sys.getenv("ADMIN_PASSWORD"))) "ADMIN_PASSWORD"
)

# Connect Cloud content IDs (from each app's URL:
# https://connect.posit.cloud/<account>/content/<content-id>).
# CONNECT_CONTENT_ID overrides these, e.g. from a GitHub Actions variable.
TARGETS <- list(
    dev  = list(app_name = "survivor_dev", content_id = "01a283f7-7834-b86b-c38c-a6e9deb02509"),
    prod = list(app_name = "survivor",     content_id = "01a283fd-0a04-3f5b-cc3d-69d8eaa0c3f4")
)


# target ----
args <- commandArgs(trailingOnly = TRUE)
target_name <- if (length(args)) args[[1]] else Sys.getenv("DEPLOY_TARGET", "prod")
if (!target_name %in% names(TARGETS)) {
    cli::cli_abort("Unknown target {.val {target_name}}, use one of {.val {names(TARGETS)}}")
}
target <- TARGETS[[target_name]]
content_id <- Sys.getenv("CONNECT_CONTENT_ID")
if (!nzchar(content_id)) content_id <- target$content_id
if (!nzchar(content_id)) {
    cli::cli_abort("No Connect Cloud content id for {.val {target_name}}. Set it in {.path deploy/rsconnect_deploy.R} or CONNECT_CONTENT_ID.")
}


# rsconnect version ----
# >= 1.12.0 is needed so redeploys never wipe secrets set on the content
if (utils::packageVersion("rsconnect") < MIN_RSCONNECT) {
    cli::cli_abort(c(
        "rsconnect >= {MIN_RSCONNECT} is required, found {utils::packageVersion('rsconnect')}.",
        i = "Run {.code renv::install('rstudio/rsconnect@v1.12.1'); renv::snapshot()}"
    ))
}


# auth: Connect Cloud ----
client_id     <- Sys.getenv("RSCONNECT_CLIENT_ID")
client_secret <- Sys.getenv("RSCONNECT_CLIENT_SECRET")
cc_accounts   <- rsconnect::accounts(server = CC_SERVER)

if (nzchar(client_id) && nzchar(client_secret)) {
    cli::cli_alert_info("Authenticating with Connect Cloud using client credentials...")
    rsconnect::connectCloudClientCredentials(
        clientId     = client_id,
        clientSecret = client_secret,
        accountName  = CC_ACCOUNT
    )
} else if (!CC_ACCOUNT %in% cc_accounts$name) {
    cli::cli_alert_info("No Connect Cloud account registered locally, logging in via browser...")
    rsconnect::connectCloudUser()
} else {
    cli::cli_alert_success("Using registered Connect Cloud account {.val {CC_ACCOUNT}}")
}


# secret: Google service account key ----
if (!nzchar(Sys.getenv("GCP_SERVICE_ACCOUNT_KEY_BASE64"))) {
    key_path <- ".secrets/gcp-service-account.json"
    if (!file.exists(key_path)) {
        cli::cli_abort(c(
            "GCP_SERVICE_ACCOUNT_KEY_BASE64 is not set and {.path {key_path}} doesn't exist.",
            i = "The app needs this key on Connect Cloud to read Google Sheets."
        ))
    }
    cli::cli_alert_info("Encoding {.path {key_path}} into GCP_SERVICE_ACCOUNT_KEY_BASE64 for this deploy")
    Sys.setenv(GCP_SERVICE_ACCOUNT_KEY_BASE64 = base64enc::base64encode(key_path))
}


# deploy ----
cli::cli_alert_info("Deploying {.val {target$app_name}} ({target_name}) to Connect Cloud content {.val {content_id}}...")
rsconnect::deployApp(
    appDir      = ".",
    appId       = content_id,
    account     = CC_ACCOUNT,
    server      = CC_SERVER,
    envVars     = SECRET_VARS,
    forceUpdate = TRUE
)
