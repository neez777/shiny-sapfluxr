# The app needs the rebuilt sapfluxr. When the installed copy is older, load
# the source that sits next to this repository.
local({
  have <- getNamespaceVersion("sapfluxr")
  if (utils::compareVersion(have, "0.9.3.9000") < 0) {
    stop("These tests need sapfluxr 0.9.3.9000 or later; ", have, " is loaded.",
         call. = FALSE)
  }
})
