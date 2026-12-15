# Stream each compressed CSV to a temporary file before making it available.
restore_csv <- function(path, expected) {
  if (file.exists(path)) return(invisible(NULL))
  stopifnot(file.exists(paste0(path,".xz")))
  temporary <- tempfile(tmpdir=dirname(path))
  on.exit(unlink(temporary))
  input <- xzfile(paste0(path,".xz"),"rb")
  output <- file(temporary,"wb")
  tryCatch({
    repeat {
      bytes <- readBin(input,"raw",8388608L)
      if (!length(bytes)) break
      writeBin(bytes,output)
    }
  },finally={close(input);close(output)})
  stopifnot(unname(tools::md5sum(temporary))==expected,
            !file.exists(path),file.rename(temporary,path))
}
