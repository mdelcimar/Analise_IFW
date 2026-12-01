#!/usr/bin/env Rscript

required_packages <- c("readr", "dplyr", "ggplot2")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Instale os pacotes necessários antes de executar: ",
    paste(missing_packages, collapse = ", ")
  )
}

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_arg[[1L]])
script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
input_path <- file.path(script_dir, "https.csv.gz")
output_dir <- file.path(script_dir, "graficos_https")
chunk_size <- 50000L

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  if (identical(args, c("--help")) || identical(args, c("-h"))) {
    cat(
      "Uso: Rscript analisar_https.R [caminho/para/https.csv.gz]\n",
      "Por padrão, lê https.csv.gz na pasta do script e salva os gráficos ",
      "em graficos_https/.\n",
      sep = ""
    )
    quit(status = 0L)
  }
  if (length(args) != 1L) {
    stop("Informe no máximo um caminho para o arquivo CSV compactado.")
  }
  input_path <- args[[1L]]
}

if (!file.exists(input_path)) {
  stop("Arquivo não encontrado: ", input_path)
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

error_code_meanings <- c(
  AH00026 = "URI contém barra codificada; solicitação recusada.",
  AH00094 = "Linha de comando usada para iniciar o Apache.",
  AH00096 = "Arquivo de PID do Apache removido.",
  AH00126 = "URI inválida recebida na solicitação.",
  AH00128 = "Arquivo solicitado não existe.",
  AH00130 = "Arquivo solicitado não existe.",
  AH00135 = "Método HTTP inválido na solicitação.",
  AH00161 = "Servidor atingiu o limite de workers simultâneos.",
  AH00162 = "Servidor ocupado; novos processos filhos foram iniciados.",
  AH00163 = "Apache iniciou e está pronto para operar.",
  AH00164 = "Informação da data de compilação do servidor Apache.",
  AH00169 = "Apache recebeu sinal de encerramento.",
  AH00171 = "Reinicialização gradual do Apache solicitada.",
  AH00561 = "Cabeçalho da solicitação excedeu o limite permitido.",
  AH00565 = "Linha da solicitação excedeu o limite permitido.",
  AH00830 = "Cache compartilhado de sessões SSL inicializado.",
  AH01276 = "Diretório sem índice; listagem não permitida pela configuração.",
  AH01382 = "Tempo limite ao ler os cabeçalhos da solicitação.",
  AH01587 = "Cabeçalho Content-Length inválido.",
  AH01630 = "Acesso negado pela configuração do servidor.",
  AH01876 = "Versões de compilação do mod_ssl e da biblioteca SSL.",
  AH01887 = "Inicialização dos servidores virtuais SSL.",
  AH01909 = "Certificado SSL não corresponde ao nome do servidor.",
  AH01914 = "Configuração do protocolo SSL para o servidor.",
  AH01964 = "Conexão SSL estabelecida com um processo filho do Apache.",
  AH01991 = "Falha ao ler dados pelo filtro de entrada SSL.",
  AH01992 = "Erro de leitura da biblioteca SSL.",
  AH01996 = "Handshake SSL falhou: tráfego HTTP recebido na porta HTTPS.",
  AH01998 = "Conexão SSL encerrada abruptamente.",
  AH02006 = "Handshake SSL interrompido porque a conexão foi fechada.",
  AH02008 = "Erro da biblioteca SSL durante o handshake.",
  AH02031 = "SNI informado, mas o nome do servidor não veio na solicitação HTTP.",
  AH02032 = "Nome SNI incompatível com o nome informado na solicitação HTTP.",
  AH02042 = "Renegociação SSL iniciada pelo cliente foi recusada.",
  AH02568 = "Certificado e chave privada configurados para o servidor."
)

metrics <- list(
  log_type = list(),
  module = list(),
  severity = list(),
  error_code = list(),
  client_ip = list()
)
error_messages <- list()
rows_read <- 0L

add_counts <- function(data, column) {
  values <- trimws(as.character(data[[column]]))
  valid <- !is.na(values) & nzchar(values)
  if (!any(valid)) return(data.frame())
  data.frame(value = values[valid], stringsAsFactors = FALSE) |>
    dplyr::count(value, name = "n")
}

process_chunk <- function(data, position) {
  rows_read <<- rows_read + nrow(data)
  for (column in names(metrics)) {
    metrics[[column]][[length(metrics[[column]]) + 1L]] <<-
      add_counts(data, column)
  }

  valid_codes <- !is.na(data$error_code) & nzchar(trimws(data$error_code))
  valid_messages <- valid_codes & !is.na(data$message) &
    nzchar(trimws(data$message))
  if (any(valid_messages)) {
    messages <- data.frame(
      error_code = trimws(data$error_code[valid_messages]),
      message = trimws(data$message[valid_messages]),
      stringsAsFactors = FALSE
    ) |>
      dplyr::group_by(error_code) |>
      dplyr::summarise(message = dplyr::first(message), .groups = "drop")
    error_messages[[length(error_messages) + 1L]] <<- messages
  }

  if (position %% (chunk_size * 20L) == 0L) {
    message(
      "Registros lidos: ",
      format(rows_read, big.mark = ".", scientific = FALSE)
    )
  }
}

message("Lendo ", basename(input_path), " em blocos...")
readr::read_csv_chunked(
  input_path,
  callback = readr::DataFrameCallback$new(process_chunk),
  chunk_size = chunk_size,
  col_types = readr::cols(.default = readr::col_character()),
  progress = TRUE,
  show_col_types = FALSE
)
message(
  "Leitura concluída: ",
  format(rows_read, big.mark = ".", scientific = FALSE),
  " registros."
)

combine_counts <- function(column) {
  parts <- metrics[[column]]
  if (length(parts) == 0L) return(data.frame(value = character(), n = integer()))
  dplyr::bind_rows(parts) |>
    dplyr::group_by(value) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
}

save_bar <- function(data, title, filename, top = Inf) {
  if (nrow(data) == 0L) {
    message("Sem dados para gerar: ", title)
    return(invisible(NULL))
  }
  data <- data |>
    dplyr::arrange(dplyr::desc(n)) |>
    dplyr::slice_head(n = top)
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = stats::reorder(label, n), y = n)
  ) +
    ggplot2::geom_col(fill = "#3569a8") +
    ggplot2::coord_flip() +
    ggplot2::labs(title = title, x = NULL, y = "Registros") +
    ggplot2::theme_minimal()
  height <- if (nrow(data) > 15L) max(8, nrow(data) * 0.38) else 6
  ggplot2::ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = 12,
    height = height,
    dpi = 150,
    limitsize = FALSE
  )
}

log_type_data <- combine_counts("log_type")
names(log_type_data)[names(log_type_data) == "value"] <- "label"
save_bar(
  log_type_data,
  "Registros por tipo de log (acesso e erros)",
  "https_log_type.png"
)

module_data <- combine_counts("module")
names(module_data)[names(module_data) == "value"] <- "label"
save_bar(module_data, "Uso dos módulos Apache", "https_module.png")

severity_data <- combine_counts("severity")
names(severity_data)[names(severity_data) == "value"] <- "label"
save_bar(severity_data, "Registros por severidade", "https_severity.png")

error_data <- combine_counts("error_code")
names(error_data)[names(error_data) == "value"] <- "error_code"
if (nrow(error_data) > 0L) {
  observed_messages <- if (length(error_messages) > 0L) {
    dplyr::bind_rows(error_messages) |>
      dplyr::group_by(error_code) |>
      dplyr::summarise(message = dplyr::first(message), .groups = "drop")
  } else {
    data.frame(error_code = character(), message = character())
  }
  error_data <- error_data |>
    dplyr::left_join(observed_messages, by = "error_code") |>
    dplyr::mutate(
      meaning = unname(error_code_meanings[error_code]),
      meaning = dplyr::if_else(
        is.na(meaning) | !nzchar(meaning),
        paste0("Mensagem registrada: ", dplyr::coalesce(message, "não disponível")),
        meaning
      ),
      label = paste0(error_code, " — ", meaning)
    )
  readr::write_csv(
    error_data |> dplyr::select(error_code, meaning, n),
    file.path(output_dir, "https_error_code_legenda.csv")
  )
  save_bar(
    error_data,
    "Frequência dos códigos de erro Apache e seus significados",
    "https_error_code.png"
  )
} else {
  message("Nenhum error_code preenchido; gráfico de códigos não gerado.")
}

client_data <- combine_counts("client_ip") |>
  dplyr::arrange(dplyr::desc(n)) |>
  dplyr::slice_head(n = 10L)
names(client_data)[names(client_data) == "value"] <- "label"
save_bar(
  client_data,
  "10 endereços client_ip com mais referências",
  "https_top_10_client_ip.png"
)

message("Gráficos e legenda salvos em: ", output_dir)
