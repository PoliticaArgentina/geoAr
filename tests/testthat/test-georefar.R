test_that("get_* functions omit scalar NA parameters with a warning and reject non-scalar NAs", {
  testthat::local_mocked_bindings(check_internet = function() invisible(NULL))

  captured_urls <- character()
  httr2::local_mocked_responses(function(req) {
    captured_urls <<- c(captured_urls, req$url)
    httr2::response_json(body = list(
      provincias = list(list(id = "06", nombre = "Buenos Aires"))
    ))
  })

  expect_warning(
    res <- get_provincias(nombre = NA, id = "06"),
    "nombre"
  )
  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), 1)
  expect_false(grepl("nombre=", captured_urls[1]))
  expect_match(captured_urls[1], "id=06")

  expect_error(
    get_provincias(id = c("06", NA)),
    "no escalares"
  )

  expect_no_warning(get_provincias(id = "06"))
})

test_that("get_calles allows scalar NA for max and inicio while rejecting invalid or mixed vectors", {
  testthat::local_mocked_bindings(check_internet = function() invisible(NULL))

  captured_urls <- character()
  httr2::local_mocked_responses(function(req) {
    captured_urls <<- c(captured_urls, req$url)
    httr2::response_json(body = list(
      calles = list(list(id = "1", nombre = "CORRIENTES"))
    ))
  })

  expect_warning(
    res <- get_calles(nombre = "Corrientes", max = NA, inicio = NA_real_),
    "inicio.*max"
  )
  expect_equal(nrow(res), 1)
  expect_false(grepl("max=", captured_urls[1]))
  expect_false(grepl("inicio=", captured_urls[1]))

  expect_error(
    get_calles(nombre = "Corrientes", max = 5001),
    "5000"
  )
  expect_error(
    get_calles(nombre = "Corrientes", max = c(5001, NA)),
    "5000"
  )
  expect_error(
    get_calles(nombre = "Corrientes", max = 5000, inicio = 5001),
    "10.000"
  )
  expect_error(
    get_calles(nombre = "Corrientes", max = 10, inicio = c(5, NA)),
    "10.000"
  )
})

test_that("post_*_bulk functions accept NAs with a warning and serialize typed NAs as JSON null", {
  testthat::local_mocked_bindings(check_internet = function() invisible(NULL))

  captured_jsons <- character()
  httr2::local_mocked_responses(function(req) {
    rendered_json <- as.character(do.call(
      jsonlite::toJSON,
      c(list(x = req$body$data), req$body$params)
    ))
    captured_jsons <<- c(captured_jsons, rendered_json)
    endpoint <- basename(req$url)
    item <- if (endpoint == "direcciones") {
      list(nomenclatura = "MAIPU 100")
    } else {
      list(id = "1", nombre = "CORRIENTES")
    }
    httr2::response_json(body = list(
      resultados = list(stats::setNames(list(list(item)), endpoint))
    ))
  })

  expect_warning(
    res_calles <- post_calles_bulk(list(
      list(nombre = "CORRIENTES", provincia = NA, max = NA_real_, inicio = NA_integer_)
    )),
    "provincia, max, inicio"
  )
  expect_equal(nrow(res_calles), 1)
  expect_false(grepl('"NA"', captured_jsons[1], fixed = TRUE))
  parsed_calles <- jsonlite::fromJSON(captured_jsons[1], simplifyVector = FALSE)
  expect_null(parsed_calles$calles[[1]]$provincia)
  expect_null(parsed_calles$calles[[1]]$max)
  expect_null(parsed_calles$calles[[1]]$inicio)

  expect_warning(
    res_dir <- post_direcciones_bulk(list(
      list(direccion = "MAIPU 100", provincia = NA)
    )),
    "provincia"
  )
  expect_equal(nrow(res_dir), 1)

  expect_warning(
    res_prov <- post_provincias_bulk(list(
      list(nombre = NA)
    )),
    "nombre"
  )
  expect_equal(nrow(res_prov), 1)

  expect_warning(
    res_nested <- post_provincias_bulk(list(
      list(nombre = "Cordoba", interseccion = list(y = NA))
    )),
    "interseccion"
  )
  expect_equal(nrow(res_nested), 1)
  parsed_nested <- jsonlite::fromJSON(captured_jsons[length(captured_jsons)], simplifyVector = FALSE)
  expect_null(parsed_nested$provincias[[1]]$interseccion$y)

  for (fn_info in list(
    list(fn = post_departamentos_bulk, ep = "departamentos", q = list(nombre = "Rosario", provincia = NA)),
    list(fn = post_localidades_bulk, ep = "localidades", q = list(nombre = "Palermo", provincia = NA)),
    list(fn = post_municipios_bulk, ep = "municipios", q = list(nombre = "La Plata", provincia = NA)),
    list(fn = post_ubicacion_bulk, ep = "ubicacion", q = list(lat = -34.6, lon = -58.38, campos = NA)),
    list(fn = post_localidades_censales_bulk, ep = "localidades-censales", q = list(nombre = "Agua de Oro", provincia = NA)),
    list(fn = post_asentamientos_bulk, ep = "asentamientos", q = list(nombre = "Costa", provincia = NA))
  )) {
    expected_warn <- if (fn_info$ep == "ubicacion") "campos" else "provincia"
    expect_warning(
      res_other <- fn_info$fn(list(fn_info$q)),
      expected_warn
    )
    expect_equal(nrow(res_other), 1)
  }

  expect_no_warning(
    post_provincias_bulk(list(list(nombre = "Cordoba")))
  )

  expect_error(
    post_calles_bulk(list(list(nombre = "CORRIENTES", max = 5001))),
    "5000"
  )
  expect_error(
    post_calles_bulk(list(list(nombre = "CORRIENTES", max = c(5001, NA)))),
    "5000"
  )
  expect_error(
    post_calles_bulk(list(list(nombre = "CORRIENTES", max = c(10, NA)))),
    "5000"
  )
  expect_error(
    post_calles_bulk(list(list(nombre = "CORRIENTES", inicio = -1))),
    "positivo"
  )
  expect_error(
    post_calles_bulk(list(list(nombre = "CORRIENTES", inicio = c(-1, NA)))),
    "positivo"
  )
})
