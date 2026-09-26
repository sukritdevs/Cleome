
estimate_network_core <- function(df, method, params) {
  switch(method,

    cor = {
      shiny::incProgress(0.4, message = "Computing correlations…")
      bootnet::estimateNetwork(df, default = "cor", corMethod = "cor")
    }
  )
}
