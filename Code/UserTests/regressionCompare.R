# Regression comparison, step 2: compare the results of two runs of
# regressionRun.R (an older and a newer package version). Prints, per call,
# the elapsed time, the kind of result, differences in rows, columns, values
# and column classes, and changed messages and warnings; then the changes in
# the exported functions and their arguments.
#
# Usage (from this folder):  Rscript regressionCompare.R <old.rds> <new.rds> > output/compare.txt

a <- commandArgs(TRUE)
if (length(a) != 2) stop("usage: Rscript regressionCompare.R <old.rds> <new.rds>")
o <- readRDS(a[1]); n <- readRDS(a[2])
cat("old:", o$version, " new:", n$version, "\n")

desc <- function(v) {
  if (inherits(v, "runError")) return(paste("ERROR:", v$msg))
  if (is.data.frame(v)) return(sprintf("data.frame %d x %d", nrow(v), ncol(v)))
  if (is.list(v)) return(sprintf("list(%d): %s", length(v), paste(head(names(v), 8), collapse = ",")))
  paste(class(v), collapse = "/")
}
cmpdf <- function(x, y) {
  r <- character()
  if (nrow(x) != nrow(y)) r <- c(r, sprintf("rows %d -> %d", nrow(x), nrow(y)))
  rm <- setdiff(names(x), names(y)); ad <- setdiff(names(y), names(x))
  if (length(rm)) r <- c(r, paste("cols removed:", paste(rm, collapse = ",")))
  if (length(ad)) r <- c(r, paste("cols added:", paste(ad, collapse = ",")))
  cm <- intersect(names(x), names(y))
  if (!identical(cm, intersect(names(y), names(x)))) r <- c(r, "column order differs")
  for (cc in cm) if (!identical(class(x[[cc]]), class(y[[cc]])))
    r <- c(r, sprintf("col %s class %s -> %s", cc, class(x[[cc]])[1], class(y[[cc]])[1]))
  if (nrow(x) == nrow(y)) {
    for (cc in cm) {
      ae <- all.equal(x[[cc]], y[[cc]], check.attributes = FALSE)
      if (!isTRUE(ae)) r <- c(r, sprintf("col %s: %s", cc, paste(head(ae, 2), collapse = "; ")))
    }
  } else for (k in intersect(c("date", "year"), cm)) {
    r <- c(r, sprintf("%s range %s..%s -> %s..%s", k, min(x[[k]], na.rm = TRUE), max(x[[k]], na.rm = TRUE),
                      min(y[[k]], na.rm = TRUE), max(y[[k]], na.rm = TRUE)))
  }
  if (!length(r)) "EQUAL" else r
}
short <- function(x) unique(substr(gsub("[[:space:]]+", " ", x), 1, 160))

for (nm in union(names(o$calls), names(n$calls))) {
  co <- o$calls[[nm]]; cn <- n$calls[[nm]]
  if (is.null(co) || is.null(cn)) { cat("\n###", nm, "only in", if (is.null(co)) "new" else "old", "run\n"); next }
  vo <- co$value; vn <- cn$value
  cat("\n###", nm, sprintf("[%.1fs -> %.1fs]", co$time, cn$time), "\n")
  cat("  old:", desc(vo), "\n  new:", desc(vn), "\n")
  if (is.data.frame(vo) && is.data.frame(vn)) {
    cat(paste0("  ", cmpdf(vo, vn), "\n"), sep = "")
  } else if (is.list(vo) && is.list(vn) && !inherits(vo, "runError") && !inherits(vn, "runError")) {
    if (!identical(names(vo), names(vn))) cat("  list names differ\n")
    for (k in intersect(names(vo), names(vn))) {
      if (is.data.frame(vo[[k]]) && is.data.frame(vn[[k]])) cat(paste0("  [", k, "] ", cmpdf(vo[[k]], vn[[k]]), "\n"), sep = "")
      else cat("  [", k, "]", if (isTRUE(all.equal(vo[[k]], vn[[k]]))) "EQUAL" else "DIFF", "\n")
    }
  } else if (!inherits(vo, "runError") && !inherits(vn, "runError")) {
    ae <- all.equal(vo, vn); cat("  value:", if (isTRUE(ae)) "EQUAL" else paste(head(ae, 3), collapse = "; "), "\n")
  }
  for (k in c("messages", "warnings")) {
    mo <- short(co[[k]]); mn <- short(cn[[k]])
    if (!identical(mo, mn)) cat("  ", k, " old: ", paste(head(mo, 4), collapse = " | "),
                                "\n  ", k, " new: ", paste(head(mn, 4), collapse = " | "), "\n", sep = "")
  }
}

cat("\n\n======== exported functions and arguments ========\n")
cat("Removed functions:", setdiff(names(o$api), names(n$api)), "\n")
cat("New functions:", setdiff(names(n$api), names(o$api)), "\n")
for (f in intersect(names(o$api), names(n$api))) {
  ao <- o$api[[f]]; an <- n$api[[f]]
  rm <- setdiff(names(ao), names(an)); ad <- setdiff(names(an), names(ao))
  ch <- Filter(function(x) !identical(ao[[x]], an[[x]]), intersect(names(ao), names(an)))
  ord <- !identical(intersect(names(ao), names(an)), intersect(names(an), names(ao)))
  if (length(rm) || length(ad) || length(ch) || ord) {
    cat("\n==", f, "\n")
    if (length(rm)) cat("  removed args:", rm, "\n")
    if (length(ad)) cat("  new args:", paste0(ad, "=", unlist(an[ad])), "\n")
    for (x in ch) cat("  default", x, ":", ao[[x]], "->", an[[x]], "\n")
    if (ord) cat("  argument order changed:", names(ao), "->", names(an), "\n")
  }
}

cat("\n\n======== elapsed seconds (single run; total) ========\n")
tm <- function(r) sum(sapply(r$calls, `[[`, "time"))
cat("old:", round(tm(o)), " new:", round(tm(n)), "\n")
