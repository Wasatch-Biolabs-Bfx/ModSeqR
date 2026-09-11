# Each operation owns its staging cleanup. Never delete user tables based on
# a name prefix, and do not treat VACUUM as a process-memory release operation.
.modhelper_cleanup <- function(mod_db) invisible(mod_db)
