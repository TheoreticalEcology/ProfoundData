# example requires that a sql DB is registered via setDB(dbfile)
# without a registered DB (see setDB()), the functions stop with an error

\dontrun{
# writes the report to tempdir() and returns its path
report <- reportDB()
}
