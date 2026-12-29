# install.packages(c("shinylive", "httpuv"))   # first time only

apps <- c("bayes","bayesianht","conjugate","contingency","difference","dist","experiment","nbamockdraft","normalconj","outlier","paired","partial","socks","symbol","test")

for (app in apps) {
  shinylive::export(app, "docs", subdir = app)
}

# Stops GitHub running its Jekyll site builder on your files
file.create("docs/.nojekyll")

# Simple home page linking to each app
links <- sprintf('<li><a href="%s/">%s</a></li>', apps, apps)
writeLines(c("<h1>My Shiny apps</h1><ul>", links, "</ul>"), "docs/index.html")

# Preview locally
httpuv::runStaticServer("docs")