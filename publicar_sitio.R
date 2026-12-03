# Exporta la app como sitio estático (Shinylive) para subirlo a Cloudflare Pages
# (pages.dev) o GitHub Pages. La app corre en el navegador de cada persona:
# no necesita tu R abierto ni un servidor.

# 1. Paquetes ------
pacman::p_load(shinylive, httpuv)

# 2. Carpeta limpia solo con lo que usa la app ------
# (así no se cuela al sitio público el .Renviron ni los Excel con datos reales)
destino <- "../cobro_regalos_site"
temporal <- file.path(tempdir(), "cobro_regalos_app")
unlink(temporal, recursive = TRUE)
dir.create(temporal)
file.copy(c("app.R", "R", "www"), temporal, recursive = TRUE)

# 3. Exportar ------
unlink(destino, recursive = TRUE)
shinylive::export(temporal, destino)

# 4. Probar en el navegador antes de subir ------
# Después: Cloudflare -> Workers & Pages -> Create -> Pages -> subir la carpeta destino
httpuv::runStaticServer(destino)
