# tools/render_tutorial.R — genera la página de instrucciones estática en docs/
# (publicada con GitHub Pages desde main/docs). Reemplaza al deploy de tutorial/
# en shinyapps.io: la página no tiene lógica de servidor, así que no necesita Shiny.
#
# Uso: Rscript tools/render_tutorial.R   (desde la raíz del repo)
setwd("tutorial")
ex <- parse("app.R", encoding = "UTF-8")
for (e in ex[-length(ex)]) eval(e, globalenv())   # todo menos shinyApp()
dir.create("../docs", showWarnings = FALSE)
htmltools::save_html(ui, file = "../docs/index.html", libdir = "lib", lang = "es")
file.copy(list.files("www", full.names = TRUE), "../docs", overwrite = TRUE)
