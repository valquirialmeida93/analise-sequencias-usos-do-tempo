# Executa os 15 scripts na ordem, cada um em uma sessão limpa do R.
# Rodar a partir da pasta principal do projeto (onde está o arquivo .Rproj).

scripts <- list.files(
  pattern = "^[0-9]{2}_.*\\.R$",
  recursive = TRUE
)
scripts <- scripts[startsWith(scripts, paste0(substr(scripts, 1, 1), "_"))]
scripts <- scripts[order(basename(scripts))]

for (script in scripts) {
  message("Executando ", script)
  situacao <- system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(script)
  )
  if (situacao != 0) stop("O script parou com erro: ", script)
}
