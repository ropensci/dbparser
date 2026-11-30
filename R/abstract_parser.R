AbstractParser <- R6::R6Class(
    "AbstractParser",
    public = list(
      initialize = function(tibble_name = NULL,
                            object_node = NULL,
                            main_node = NULL,
                            secondary_node = NULL,
                            id = NULL) {
        private$tibble_name    <- tibble_name
        private$object_node    <- object_node
        private$main_node      <- main_node
        private$secondary_node <- secondary_node
        private$id             <- id

      },
      parse = function() {
        parsed_tbl        <- private$parse_record()
        if (NROW(parsed_tbl) == 0) {
          # no record has this node: keep the table's columns, zero rows
          empty_tbl <- empty_drugbank_table(private$tibble_name)
          if (!is.null(empty_tbl)) {
            return(empty_tbl)
          }
        }
        parsed_tbl        <- as_tibble(parsed_tbl)
        names(parsed_tbl) <- gsub(pattern     = "-",
                                  replacement = "_",
                                  x           =  names(parsed_tbl))
        parsed_tbl
      }
    ),
    private = list(
      tibble_name = NULL,
      object_node = NULL,
      main_node = NULL,
      secondary_node = NULL,
      id = NULL,
      parse_record = function() {
        message("I am the abstract parser, please use proper parser")
      }
    )
  )
