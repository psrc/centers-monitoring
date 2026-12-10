library(rsconnect)

# official version ----

deployApp(account = 'psrcwa',
         appName = 'centers-monitoring',
         appTitle = 'PSRC Centers Dashboard')

rsconnect::migrateToConnectCloud(
  appPath = "C:/Users/chelmann/OneDrive - PSRC/coding/centers-monitoring",
  contentId = "01a25bff-8f75-1e6b-dd32-76d84471ccd4"
)
