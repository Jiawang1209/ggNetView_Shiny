app_result <- function(ok, value = NULL, message = NULL, warnings = character(), trace = NULL) {
  structure(
    list(
      ok = isTRUE(ok),
      value = value,
      message = message,
      warnings = warnings,
      trace = trace
    ),
    class = "ggnetview_app_result"
  )
}

app_success <- function(value = NULL, message = NULL, warnings = character()) {
  app_result(TRUE, value = value, message = message, warnings = warnings)
}

app_failure <- function(message, trace = NULL, warnings = character()) {
  app_result(FALSE, value = NULL, message = message, warnings = warnings, trace = trace)
}

# Read identifiers as text, including numeric-looking values such as 001.
# Classify by the header before dropping the first column of a matrix.
upload_header_type <- function(columns) {
  columns <- tolower(columns)
  has <- function(...) all(c(...) %in% columns)
  if (has("ontology", "id", "count")) return("enrich_go")
  if (has("node1", "node2", "combined_score")) return("stringdb")
  if (has("source", "target") || has("from", "to")) return("edge_table")
  if (has("sample", "group")) return("sample_metadata")
  if (any(c("node", "name", "id") %in% columns)) {
    if (any(c("module", "modularity") %in% columns)) return("module_table")
    if (any(c("label", "type") %in% columns)) return("node_table")
    if (any(c("class", "group") %in% columns)) return("annotation")
  }
  "unknown"
}

read_user_table <- function(path, filename = path, requested_type = "auto", nrows = -1L) {
  ext <- tolower(tools::file_ext(filename))
  if (!ext %in% c("csv", "tsv", "txt")) {
    stop("请选择 CSV、TSV 或制表符分隔的 TXT 文件。", call. = FALSE)
  }
  delim <- if (identical(ext, "csv")) "," else "\t"
  read_input <- function(...) {
    utils::read.table(
      path, header = TRUE, row.names = NULL, sep = delim, check.names = FALSE,
      stringsAsFactors = FALSE, comment.char = "", quote = "\"", ...
    )
  }
  header <- names(read_input(nrows = 0L))
  if (length(header) < 2L || any(!nzchar(trimws(header[-1])))) {
    stop("至少需要两列，请检查表头及分隔符。", call. = FALSE)
  }
  if (anyDuplicated(header)) stop("列名重复，请使用唯一的列名。", call. = FALSE)
  detected <- upload_header_type(header)
  type <- if (identical(requested_type, "auto")) detected else requested_type
  matrix_input <- type %in% c("matrix", "env_matrix", "adjacency", "wgcna_tom", "unknown")
  classes <- rep(NA_character_, length(header))
  if (matrix_input) {
    classes[1L] <- "character"
  } else {
    # The detector ignores case, but downstream APIs require exact field names.
    # Match only reserved fields, leaving any custom columns and their order intact.
    canonical <- switch(type,
      sample_metadata = c("Sample", "Group"),
      stringdb = c("node1", "node2", "combined_score"),
      enrich_go = c("ONTOLOGY", "ID", "Count"),
      edge_table = "weight",
      character()
    )
    matched <- match(tolower(header), tolower(canonical))
    reserved <- !is.na(matched)
    if (anyDuplicated(matched[reserved])) stop("列名重复，请检查大小写不同的同名字段。", call. = FALSE)
    if (type == "enrich_go" && sum(reserved) != length(canonical)) {
      stop("GO 富集表须包含 ONTOLOGY、ID、Count。", call. = FALSE)
    }
    identifiers <- c("source", "target", "from", "to", "id", "node", "node1", "node2", "name", "sample")
    if (type == "sample_metadata") identifiers <- c(identifiers, "group")
    if (type == "module_table") identifiers <- c(identifiers, "group", "module", "modularity", "class")
    classes[tolower(header) %in% identifiers] <- "character"
    if (type == "edge_table" || (type == "stringdb" && !all(c("node1", "node2") %in% tolower(header)))) {
      classes[1:2] <- "character"
    } else if (!type %in% c("enrich_go", "stringdb", "sample_metadata")) {
      classes[1L] <- "character"
    }
  }
  data <- read_input(colClasses = classes, nrows = nrows)
  if (!nrow(data)) stop("文件仅含表头，请添加数据行。", call. = FALSE)
  if (!matrix_input) {
    names(data)[reserved] <- canonical[matched[reserved]]
    if (identical(type, "edge_table")) {
      cols <- tolower(names(data))
      endpoints <- if (all(c("from", "to") %in% cols)) c("from", "to") else c("source", "target")
      index <- match(endpoints, cols)
      if (!anyNA(index)) data <- data[c(index, setdiff(seq_along(data), index))]
      if ("weight" %in% names(data)) data$weight <- suppressWarnings(as.numeric(data$weight))
    }
    return(data)
  }
  ids <- data[[1]]
  if (anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids)) {
    stop("首列 ID 有缺失或重复。若首列为边的起点，请手动选择边表。", call. = FALSE)
  }
  rownames(data) <- ids
  data[[1]] <- NULL
  data
}

detect_upload_type <- function(data) {
  if (!is.matrix(data) && !is.data.frame(data)) return("unknown")
  if (is.data.frame(data)) {
    special <- upload_header_type(names(data))
    if (special != "unknown") return(special)
    if (!all(vapply(data, is.numeric, logical(1)))) return("unknown")
  } else if (!is.numeric(data)) {
    return("unknown")
  }

  if (nrow(data) == ncol(data) && nrow(data) > 0L &&
      !is.null(rownames(data)) && setequal(rownames(data), colnames(data))) {
    # Do not materialize a second dense matrix just to inspect its diagonal.
    rows <- match(colnames(data), rownames(data))
    diagonal <- if (is.matrix(data)) {
      data[cbind(rows, seq_along(rows))]
    } else {
      vapply(seq_along(rows), function(i) data[[i]][rows[i]], numeric(1))
    }
    if (isTRUE(all(abs(diagonal - 1) < 1e-8))) return("wgcna_tom")
    return("adjacency")
  }
  "matrix"
}

validate_matrix_like <- function(data) {
  if (!is.matrix(data) && !is.data.frame(data)) {
    return(app_failure("请输入矩阵或数据框。"))
  }
  if (!nrow(data) || !ncol(data)) return(app_failure("矩阵不能为空。"))
  if (is.null(rownames(data)) || anyNA(rownames(data)) || anyDuplicated(rownames(data)) ||
      any(!nzchar(trimws(rownames(data))))) {
    return(app_failure("矩阵的行 ID 不可为空或重复。"))
  }
  if (is.null(colnames(data)) || anyNA(colnames(data)) || anyDuplicated(colnames(data)) ||
      any(!nzchar(trimws(colnames(data))))) {
    return(app_failure("矩阵的列 ID 不可为空或重复。"))
  }
  converted <- as.matrix(data)
  if (!is.double(converted)) suppressWarnings(storage.mode(converted) <- "double")
  if (anyNA(converted) || !all(is.finite(converted))) {
    return(app_failure("矩阵必须为有限数值（finite numeric），请检查空值、文本、NA 与 Inf。"))
  }
  app_success(converted)
}
