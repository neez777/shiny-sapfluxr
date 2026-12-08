# The app needs the rebuilt sapfluxr. When the installed copy is older, load
# the source that sits next to this repository.
local({
  have <- getNamespaceVersion("sapfluxr")
  if (utils::compareVersion(have, "1.0.0") < 0) {
    stop("These tests need sapfluxr 1.0.0 or later; ", have, " is loaded.",
         call. = FALSE)
  }
})
