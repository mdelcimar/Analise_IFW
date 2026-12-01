#!/usr/bin/env Rscript

dns_columns <- c(
  "timestamp", "dns_host", "client_ip", "client_port", "domain",
  "view", "query_type", "flags", "dns_server", "parse_error"
)

dns_pattern <- paste0(
  "^(\\S+)\\s+(\\S+)\\s+named\\[\\d+\\]\\s+",
  "\\S+\\s+\\S+\\s+queries:\\s+info:\\s+client\\s+@\\S+\\s+",
  "(\\S+)#(\\d+)\\s+\\(([^)]*)\\):\\s+view\\s+(\\S+):\\s+",
  "query:\\s+\\S+\\s+IN\\s+(\\S+)\\s+(\\S+)\\s+",
  "\\(([^)]+)\\)(?:\\s+\\[ECS\\s+[^]]+\\])?$"
)

https_columns <- c(
  "timestamp", "host", "log_type", "event_timestamp", "module", "severity",
  "pid", "client_ip", "client_port", "error_code", "message", "referer",
  "server_name", "server_port", "parse_error"
)

https_pattern <- paste0(
  "^(\\S+)\\s+(\\S+)\\s+(apache_access|apache_error)\\s+",
  "\\[([^]]+)\\]\\s+\\[([^]:]+):([^]]+)\\]\\s+\\[pid\\s+(\\d+)\\]",
  "(?:\\s+\\[client\\s+([^]]+)\\])?\\s+(.*)$"
)

ldap_columns <- c(
  "timestamp", "host", "pid", "event_type", "connection_id", "operation_id",
  "operation", "fd", "remote_address", "base", "scope", "deref", "filter",
  "attributes", "tag", "error_code", "query_time", "elapsed_time", "entries",
  "text", "message", "parse_error"
)

router_columns <- c(
  "timestamp", "host", "process", "event_timestamp", "channel", "logtype",
  "action", "rule_action", "source_ip", "client_ip", "destination_ip",
  "source_port", "destination_port", "protocol", "service", "client_mac",
  "input_device", "output_device", "input_zone", "output_zone", "geoip_source",
  "geoip_destination", "rule_name", "bytes_up", "bytes_down", "total_bytes",
  "packets_in", "packets_out", "bytes_in", "bytes_out", "event", "vpn_id",
  "connection_id", "connection", "event_type", "session_id", "box_id",
  "additional_fields", "parse_error"
)

router_field_map <- c(
  event_timestamp = "date",
  channel = "channel",
  logtype = "logtype",
  action = "action",
  rule_action = "rule_action",
  source_ip = "src",
  client_ip = "client_ip",
  destination_ip = "dst",
  source_port = "sport",
  destination_port = "dport",
  protocol = "proto",
  service = "service",
  client_mac = "client_mac",
  input_device = "devin",
  output_device = "devout",
  input_zone = "zonein",
  output_zone = "zoneout",
  geoip_source = "geoip_src",
  geoip_destination = "geoip_dst",
  rule_name = "rule_name",
  bytes_up = "bytes_up",
  bytes_down = "bytes_down",
  total_bytes = "bytes",
  packets_in = "pkts_in",
  packets_out = "pkts_out",
  bytes_in = "bytes_in",
  bytes_out = "bytes_out",
  event = "event",
  vpn_id = "vpn_id",
  connection_id = "conn_id",
  connection = "conn",
  event_type = "type",
  session_id = "session_id",
  box_id = "box_id"
)

sql_columns <- c(
  "timestamp", "host", "event_type", "connection_id", "command", "user",
  "database", "query_type", "sql_text", "server_version", "server_port",
  "socket_path", "message", "parse_error"
)

match_groups <- function(lines, pattern, group_count) {
  matches <- regmatches(lines, regexec(pattern, lines, perl = TRUE))
  valid <- lengths(matches) == group_count + 1L
  values <- matrix("", nrow = length(lines), ncol = group_count)
  if (any(valid)) {
    values[valid, ] <- do.call(rbind, lapply(matches[valid], `[`, -1L))
  }
  list(values = values, valid = valid)
}

capture_group <- function(lines, pattern, group = 1L) {
  matches <- regmatches(lines, regexec(pattern, lines, perl = TRUE))
  vapply(matches, function(match) {
    if (length(match) > group) match[[group + 1L]] else ""
  }, character(1))
}

parse_dns <- function(lines) {
  matched <- match_groups(lines, dns_pattern, 9L)
  records <- as.data.frame(matched$values, stringsAsFactors = FALSE)
  names(records) <- dns_columns[1:9]
  records$parse_error <- ifelse(matched$valid, "", "Formato DNS não reconhecido")
  records
}

parse_https <- function(lines) {
  matched <- match_groups(lines, https_pattern, 9L)
  values <- matched$values
  tail <- values[, 9L]
  client <- values[, 8L]
  referer_present <- grepl(",\\s*referer:\\s*", tail, perl = TRUE)
  server <- capture_group(tail, "\\(server\\s+(.+):(\\d+)\\)", 1L)

  records <- data.frame(
    timestamp = values[, 1L],
    host = values[, 2L],
    log_type = values[, 3L],
    event_timestamp = values[, 4L],
    module = values[, 5L],
    severity = values[, 6L],
    pid = values[, 7L],
    client_ip = capture_group(client, "^(.*):\\d+$", 1L),
    client_port = capture_group(client, "^.*:(\\d+)$", 1L),
    error_code = capture_group(tail, "^([A-Za-z]+\\d+):", 1L),
    message = sub("^[A-Za-z]+\\d+:\\s*", "", tail, perl = TRUE),
    referer = ifelse(
      referer_present,
      sub("^.*?,\\s*referer:\\s*", "", tail, perl = TRUE),
      ""
    ),
    server_name = server,
    server_port = capture_group(tail, "\\(server\\s+.+:(\\d+)\\)", 1L),
    parse_error = ifelse(matched$valid, "", "Formato Apache não reconhecido"),
    stringsAsFactors = FALSE
  )

  records$message[referer_present] <- sub(
    ",\\s*referer:\\s*.*$",
    "",
    records$message[referer_present],
    perl = TRUE
  )
  records
}

parse_ldap <- function(lines) {
  matched <- match_groups(
    lines,
    "^(\\S+)\\s+(\\S+)\\s+slapd\\[(\\d+)\\]\\s*(.*)$",
    4L
  )
  values <- matched$values
  message <- values[, 4L]
  connection_operation <- grepl("^conn=\\d+\\s+op=\\d+\\s+", message)
  connection_event <- grepl("^conn=\\d+\\s+", message)
  operation_text <- sub("^conn=\\d+\\s+op=\\d+\\s+", "", message)
  operation <- capture_group(operation_text, "^(SEARCH RESULT|\\S+)", 1L)

  records <- data.frame(
    timestamp = values[, 1L],
    host = values[, 2L],
    pid = values[, 3L],
    event_type = ifelse(
      grepl("^daemon:", message),
      "daemon",
      ifelse(connection_operation, "operation", ifelse(connection_event, "connection", "other"))
    ),
    connection_id = capture_group(message, "^conn=(\\d+)", 1L),
    operation_id = capture_group(message, "^conn=\\d+\\s+op=(\\d+)", 1L),
    operation = ifelse(connection_operation, operation, ""),
    fd = capture_group(message, "^conn=\\d+\\s+fd=(\\d+)", 1L),
    remote_address = capture_group(message, "ACCEPT from IP=([^\\s]+)", 1L),
    base = capture_group(message, "\\bbase=\"([^\"]*)\"", 1L),
    scope = capture_group(message, "\\bscope=(\\S+)", 1L),
    deref = capture_group(message, "\\bderef=(\\S+)", 1L),
    filter = capture_group(message, "\\bfilter=\"([^\"]*)\"", 1L),
    attributes = capture_group(message, "\\battr=(.*)$", 1L),
    tag = capture_group(message, "\\btag=(\\S+)", 1L),
    error_code = capture_group(message, "\\berr=(\\S+)", 1L),
    query_time = capture_group(message, "\\bqtime=(\\S+)", 1L),
    elapsed_time = capture_group(message, "\\betime=(\\S+)", 1L),
    entries = capture_group(message, "\\bnentries=(\\S+)", 1L),
    text = capture_group(message, "\\btext=(.*)$", 1L),
    message = message,
    parse_error = ifelse(matched$valid, "", "Formato LDAP não reconhecido"),
    stringsAsFactors = FALSE
  )
  records
}

parse_router <- function(lines) {
  matched <- match_groups(
    lines,
    "^(\\S+)\\s+(\\S+)\\s+(\\S+)\\s*(.*)$",
    4L
  )
  values <- matched$values
  records <- as.data.frame(
    matrix("", nrow = length(lines), ncol = length(router_columns)),
    stringsAsFactors = FALSE
  )
  names(records) <- router_columns
  records$timestamp <- values[, 1L]
  records$host <- values[, 2L]
  records$process <- values[, 3L]

  attribute_matches <- regmatches(
    values[, 4L],
    gregexpr("[A-Za-z_][A-Za-z0-9_]*=\"(?:\\\\.|[^\"])*\"", values[, 4L], perl = TRUE)
  )
  known_fields <- names(router_field_map)
  attribute_counts <- lengths(attribute_matches)
  parse_valid <- matched$valid & attribute_counts > 0L
  pairs <- unlist(attribute_matches, use.names = FALSE)

  if (length(pairs) > 0L) {
    pair_rows <- rep.int(seq_along(attribute_matches), attribute_counts)
    keys <- sub("=\".*$", "", pairs, perl = TRUE)
    field_values <- sub("^[^=]+=\"(.*)\"$", "\\1", pairs, perl = TRUE)
    field_indices <- match(keys, unname(router_field_map))
    known <- !is.na(field_indices)

    if (any(known)) {
      field_matrix <- matrix(
        "",
        nrow = length(lines),
        ncol = length(known_fields),
        dimnames = list(NULL, known_fields)
      )
      linear_indices <- pair_rows[known] +
        (field_indices[known] - 1L) * length(lines)
      first_values <- !duplicated(linear_indices)
      field_matrix[linear_indices[first_values]] <- field_values[known][first_values]
      records[known_fields] <- as.data.frame(
        field_matrix,
        stringsAsFactors = FALSE
      )
    }

    extra <- !known
    if (any(extra)) {
      extra_rows <- pair_rows[extra]
      extra_values <- paste0(keys[extra], "=", field_values[extra])
      extra_by_row <- split(extra_values, extra_rows)
      extra_row_indices <- as.integer(names(extra_by_row))
      records$additional_fields[extra_row_indices] <- vapply(
        extra_by_row,
        paste,
        collapse = "; ",
        FUN.VALUE = character(1)
      )
    }
  }

  records$parse_error <- ifelse(
    parse_valid,
    "",
    "Evento de roteador sem atributos chave=\"valor\" reconhecidos"
  )
  records
}

parse_sql <- function(lines) {
  matched <- match_groups(
    lines,
    "^(\\S+)\\s+(\\S+)\\s+mysql-general(?:\\s+(.*))?$",
    3L
  )
  values <- matched$values
  message <- gsub("#011", "\t", values[, 3L], fixed = TRUE)
  event <- match_groups(
    message,
    paste0(
      "^\\s*(\\d+)\\s+",
      "(Connect|Query|Quit|Init DB|Prepare|Execute|Close stmt|Ping|Statistics|",
      "Field List|Change user|Reset stmt|Create DB|Drop DB|Refresh|Shutdown|Sleep)",
      "\\s+(.*)$"
    ),
    3L
  )
  command <- event$values[, 2L]
  argument <- event$values[, 3L]
  is_event <- event$valid
  is_query <- is_event & command == "Query"
  event_type <- ifelse(
    is_query,
    "query",
    ifelse(command == "Connect", "connection", ifelse(command == "Quit", "disconnect", "command"))
  )
  event_type[!is_event] <- ifelse(
    grepl("^(?:/\\S+)?mysqld, Version:", message[!is_event]),
    "server_info",
    ifelse(
      grepl("^(?:Tcp port:|Time\\s+Id\\s+Command)", trimws(message[!is_event])),
      "server_info",
      ifelse(nzchar(trimws(message[!is_event])), "sql_continuation", "empty")
    )
  )
  sql_text <- ifelse(is_event, argument, trimws(message))
  query_type <- rep("", length(lines))
  query_type[is_query] <- capture_group(
    sql_text[is_query],
    "^([[:alpha:]]+)",
    1L
  )
  database <- capture_group(argument, "\\bon\\s+(\\S+)\\s*$", 1L)
  database_from_use <- capture_group(
    argument,
    "^\\s*USE\\s+`?([^`;\\s]+)`?\\s*;?\\s*$",
    1L
  )
  database[is_query & nzchar(database_from_use)] <- database_from_use[
    is_query & nzchar(database_from_use)
  ]

  records <- data.frame(
    timestamp = values[, 1L],
    host = values[, 2L],
    event_type = event_type,
    connection_id = ifelse(is_event, event$values[, 1L], ""),
    command = ifelse(is_event, command, ""),
    user = capture_group(argument, "^([^@\\s]+)@", 1L),
    database = database,
    query_type = query_type,
    sql_text = sql_text,
    server_version = capture_group(message, "Version:\\s*([^ ]+)", 1L),
    server_port = capture_group(message, "\\bTcp port:\\s*(\\d+)", 1L),
    socket_path = capture_group(message, "Unix socket:\\s*(\\S+)", 1L),
    message = trimws(message),
    parse_error = ifelse(matched$valid, "", "Formato mysql-general não reconhecido"),
    stringsAsFactors = FALSE
  )
  records
}

parsers <- list(
  dns = parse_dns,
  https = parse_https,
  ldap = parse_ldap,
  router = parse_router,
  sql = parse_sql
)

read_log_lines <- function(input, n) {
  lines <- readLines(input, n = n, warn = FALSE)
  iconv(lines, from = "UTF-8", to = "UTF-8", sub = "\uFFFD")
}

analyze_file <- function(input_path, type) {
  input <- file(input_path, open = "r")
  on.exit(close(input))
  sample <- read_log_lines(input, n = 1000L)
  records <- parsers[[type]](sample)
  list(
    sample_lines = length(sample),
    recognized = sum(records$parse_error == "")
  )
}

write_records <- function(records, output_path, header_written) {
  write.table(
    records,
    file = output_path,
    sep = ",",
    quote = TRUE,
    qmethod = "double",
    row.names = FALSE,
    col.names = !header_written,
    append = header_written,
    na = ""
  )
}

convert_file <- function(input_path, output_path, type, chunk_size = 50000L) {
  input <- file(input_path, open = "r")
  on.exit(close(input))

  total <- 0L
  recognized <- 0L
  header_written <- FALSE
  bytes_read <- 0
  file_size <- file.info(input_path)$size
  progress <- utils::txtProgressBar(min = 0, max = 100, style = 3)
  progress_open <- TRUE
  on.exit(if (progress_open) close(progress), add = TRUE)

  repeat {
    lines <- read_log_lines(input, n = chunk_size)
    if (length(lines) == 0L) break

    records <- parsers[[type]](lines)
    write_records(records, output_path, header_written)
    header_written <- TRUE
    total <- total + length(lines)
    recognized <- recognized + sum(records$parse_error == "")
    bytes_read <- bytes_read + sum(nchar(lines, type = "bytes") + 1)

    percentage <- if (is.finite(file_size) && file_size > 0) {
      min(100, bytes_read / file_size * 100)
    } else {
      100
    }
    utils::setTxtProgressBar(progress, percentage)
  }

  if (!header_written) {
    empty_records <- as.data.frame(
      matrix(character(), nrow = 0L, ncol = switch(
        type,
        dns = length(dns_columns),
        https = length(https_columns),
        ldap = length(ldap_columns),
        router = length(router_columns),
        sql = length(sql_columns)
      )),
      stringsAsFactors = FALSE
    )
    names(empty_records) <- switch(
      type,
      dns = dns_columns,
      https = https_columns,
      ldap = ldap_columns,
      router = router_columns,
      sql = sql_columns
    )
    write_records(empty_records, output_path, FALSE)
  }

  utils::setTxtProgressBar(progress, 100)
  close(progress)
  progress_open <- FALSE
  cat(
    "\nCSV criado: ", output_path,
    "\nLinhas lidas: ", total,
    "\nRegistros reconhecidos: ", recognized,
    "\nRegistros não reconhecidos: ", total - recognized,
    "\n",
    sep = ""
  )
  invisible(c(lines_read = total, recognized = recognized))
}

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_dir <- if (length(script_arg) > 0L) {
  script_path <- sub("^--file=", "", script_arg[[1L]])
  script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
  dirname(normalizePath(script_path, winslash = "/"))
} else {
  getwd()
}

args <- commandArgs(trailingOnly = TRUE)
if ("--help" %in% args || "-h" %in% args) {
  cat(
    "Uso: Rscript convertlog.R [--output-dir PASTA] [dns.log https.log ldap.log router.log sql.log ...]\n",
    "Sem arquivos informados, converte somente os cinco .log suportados na pasta do script.\n",
    "Cada arquivo gera um CSV com colunas próprias para o respectivo formato.\n",
    sep = ""
  )
  quit(status = 0L)
}

output_dir_option <- which(args == "--output-dir")
if (length(output_dir_option) > 1L) {
  stop("Informe --output-dir apenas uma vez.")
}
output_dir <- NULL
if (length(output_dir_option) == 1L) {
  option_index <- output_dir_option[[1L]]
  if (option_index == length(args)) {
    stop("Informe uma pasta após --output-dir.")
  }
  output_dir <- args[[option_index + 1L]]
  args <- args[-c(option_index, option_index + 1L)]
}

supported_types <- c("dns", "https", "ldap", "router", "sql")
input_paths <- if (length(args) > 0L) {
  args
} else {
  file.path(script_dir, paste0(supported_types, ".log"))
}

input_basenames <- tolower(basename(input_paths))
input_types <- sub("\\.log$", "", input_basenames)
if (any(!grepl("\\.log$", input_basenames))) {
  stop("Somente arquivos .log podem ser analisados.")
}
if (any(!input_types %in% supported_types)) {
  stop("Arquivos suportados: dns.log, https.log, ldap.log, router.log e sql.log.")
}
if (anyDuplicated(input_types)) {
  stop("Informe cada tipo de arquivo .log no máximo uma vez.")
}
if (any(!file.exists(input_paths) | dir.exists(input_paths))) {
  missing_paths <- input_paths[!file.exists(input_paths) | dir.exists(input_paths)]
  stop("Arquivo de entrada não encontrado: ", paste(missing_paths, collapse = ", "))
}

if (!is.null(output_dir)) {
  if (!dir.exists(output_dir)) {
    stop("A pasta de saída não existe: ", output_dir)
  }
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
}

output_paths <- vapply(input_paths, function(input_path) {
  destination <- if (is.null(output_dir)) {
    dirname(normalizePath(input_path, winslash = "/", mustWork = TRUE))
  } else {
    output_dir
  }
  file.path(destination, sub("\\.log$", ".csv", basename(input_path), ignore.case = TRUE))
}, character(1))

normalized_inputs <- normalizePath(input_paths, winslash = "/", mustWork = TRUE)
normalized_outputs <- normalizePath(output_paths, winslash = "/", mustWork = FALSE)
if (any(normalized_inputs == normalized_outputs)) {
  stop("Um arquivo de saída não pode ser o mesmo arquivo de entrada.")
}

cat("Analisando as primeiras 1.000 linhas de cada arquivo .log...\n")
analysis_progress <- utils::txtProgressBar(min = 0, max = length(input_paths), style = 3)
analyses <- vector("list", length(input_paths))
for (i in seq_along(input_paths)) {
  analyses[[i]] <- analyze_file(input_paths[[i]], input_types[[i]])
  utils::setTxtProgressBar(analysis_progress, i)
}
close(analysis_progress)

for (i in seq_along(input_paths)) {
  analysis <- analyses[[i]]
  cat(sprintf(
    "- %s: %d/%d linhas reconhecidas pela análise específica de %s.\n",
    basename(input_paths[[i]]),
    analysis$recognized,
    analysis$sample_lines,
    input_types[[i]]
  ))
}

cat("\nConvertendo arquivos .log em CSV...\n")
for (i in seq_along(input_paths)) {
  cat(sprintf("%s: ", basename(input_paths[[i]])))
  convert_file(
    input_paths[[i]],
    output_paths[[i]],
    input_types[[i]]
  )
}
