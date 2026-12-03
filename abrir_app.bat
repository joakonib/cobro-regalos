@echo off
chcp 65001 > nul
rem Abre la app de cobro de regalos en el navegador (doble clic).
rem Usa el mismo R que escuchas_last; si no existe esa ruta, usa Rscript del PATH.

cd /d %~dp0
set RSCRIPT="C:\Program Files\R\R-4.6.1\bin\x64\Rscript.exe"
if not exist %RSCRIPT% set RSCRIPT=Rscript
%RSCRIPT% -e "shiny::runApp(launch.browser = TRUE)"
