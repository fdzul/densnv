#' mp_graph_foci
#'
#' @title Map of the transmission foci of a space-time link graph
#'
#' @description Links every pair of cases that are at most `spatial_scale`
#'   metres and at most `temporal_scale` days apart, builds an undirected
#'   graph with the cases as vertices and the links as edges, and takes each
#'   connected component of the graph as a transmission chain. Chains with at
#'   least `min_cases` cases are transmission foci. With the window of active
#'   transmission (the `active_transmission_days` days up to `ref_date`), a
#'   focus is "Foco activo" when all its cases are in the window, "Foco
#'   persistente" when it has cases in the window but started before it, and
#'   "Foco inactivo" when it has no cases in the window. The foci, their
#'   control areas, links and cases are drawn on an interactive map.
#'
#' @param geocoded_dataset a data frame with the geocoded cases (the state or
#'   national geocoded dataset), with the coordinates in longitude and
#'   latitude (EPSG:4326) and the date of onset of symptoms.
#' @param cve_edo INEGI key of the state ("01" to "32"). The cases are kept
#'   only if they fall inside the state or, with `locality`, inside the
#'   locality. `NULL` keeps all the cases (for example, a dataset already
#'   restricted to one area).
#' @param locality name(s) of the locality or localities of the state, as in
#'   [rgeomex::extract_locality()]; several names give a metropolitan area,
#'   for example `c("Guadalajara", "Zapopan", "Tlaquepaque", "Tonala")`.
#'   `NULL` uses the whole state.
#' @param case_status case status (column `ESTATUS_CASO` of SINAVE) of the
#'   cases to link, as codes or names, in any combination: 1 or "probable",
#'   2 or "confirmed" ("confirmado"), 3 or "discarded" ("descartado").
#'   Default `c(1, 2)`, probable and confirmed. `NULL` uses all the cases.
#' @param spatial_scale spatial scale in metres: maximum distance between two
#'   linked cases, the flight range of *Aedes aegypti* (default 400). Its
#'   abbreviation `ds` is also accepted.
#' @param temporal_scale temporal scale in days: maximum time between the
#'   onsets of two linked cases, the intrinsic + extrinsic incubation periods
#'   (default 21). Its abbreviation `dt` is also accepted.
#' @param active_transmission_days window of active transmission, in days up
#'   to `ref_date` (default 28: 21 days of incubation plus one week, so that
#'   the window covers the whole last epidemiological week). A focus with
#'   cases in this window is active.
#' @param min_cases minimum number of cases of a chain to be a focus
#'   (default 3).
#' @param buffer_m width in metres of the control area around the cases of
#'   each focus (default 200).
#' @param area_method method that draws the control area of each focus from
#'   all its cases: `"hull"` (default), the convex hull of the cases plus
#'   `spatial_scale` metres; `"circles"`, the union of circles of
#'   `spatial_scale` metres around the cases. In both, `spatial_scale` is the
#'   flight range of the mosquito and `buffer_m` is added. The same methods
#'   are used by [mp_active_foci()].
#' @param ref_date reference date (`Date` or `"YYYY-MM-DD"`). The cases with
#'   onset after it are not used. Default `NULL`, the last date of onset of
#'   the cases of the area.
#' @param map_engine package used to draw the map: `"mapgl"` (default,
#'   MapLibre), `"leaflet"` or `"mapview"`, with the style of
#'   [mp_active_foci()]: five basemaps that can be turned on and off (Esri
#'   Dark Gray, Esri Light Gray, OpenStreetMap, World Imagery, OpenTopoMap),
#'   the layers in a collapsible control, one legend per layer (shown and
#'   hidden with its layer), popups and a button to return to the area. None
#'   of them needs an API key. The map shows only the foci, their links and
#'   their cases, so that it stays light with many cases.
#' @param print_map logical. If `TRUE` (default) the map is printed.
#' @param status_col name of the column with the case status. Default
#'   `"ESTATUS_CASO"`.
#' @param lon,lat,onset names of the columns with the longitude, the latitude
#'   and the date of onset of symptoms. Default `"long"`, `"lat"` and
#'   `"FEC_INI_SIGNOS_SINT"`.
#' @param crs projected coordinate reference system in metres used to
#'   measure distances. Default EPSG:6372 (Mexico ITRF2008 / LCC).
#' @param ... the abbreviations `ds` (`spatial_scale`) and `dt`
#'   (`temporal_scale`).
#'
#' @details Two cases are linked when their distance is `<= spatial_scale`
#'   and the difference of their dates of onset is `<= temporal_scale`, the
#'   same rule as the Knox test (`denhotspots::knox_test()`). Linking is
#'   transitive: a chain can be longer than `spatial_scale` in space and
#'   `temporal_scale` in time when its cases are linked one after another.
#'   This is single-linkage clustering in space-time, that is, ST-DBSCAN with
#'   a minimum of one neighbour; `min_cases` is applied to the chains
#'   afterwards. With a whole year of cases in an endemic locality, the
#'   chains can join into one large focus; [mp_active_foci()] (DBSCAN on the
#'   window of active transmission) separates the foci of the moment. Only
#'   the pairs close in space are searched (spatial index of sf), so the
#'   method scales to tens of thousands of cases.
#'
#'   Unlike `denhotspots::transmission_chains_map()`, which draws the links
#'   and tests the space-time interaction of the whole area, this function
#'   groups the linked cases into foci and classifies them.
#'
#' @returns a list (invisibly) with:
#'   \describe{
#'     \item{map}{interactive map (mapgl, leaflet or mapview, by
#'       `map_engine`).}
#'     \item{cases}{sf (EPSG:4326) with the cases, their chain (`chain`), their
#'       focus (`focus`, NA when the chain has fewer than `min_cases` cases)
#'       and the status of the focus (`focus_status`).}
#'     \item{links}{sf (EPSG:4326, LINESTRING) with one line per link and its
#'       distance (m) and time (days).}
#'     \item{foci}{sf (EPSG:4326, POLYGON) with one row per focus: the
#'       columns of `foci_table` and the control area (convex hull of its
#'       cases or circles around them, by `area_method`, plus
#'       `spatial_scale` and `buffer_m`).}
#'     \item{foci_table}{data frame with one row per focus: focus, number of
#'       cases (`n_cases`), first and last date of onset (`first_onset`,
#'       `last_onset`), duration in calendar days, first and last day included (`duration_days`), whether it has
#'       cases in the window of active transmission (`cases_in_window`) and
#'       whether it started in it (`started_in_window`), and its status
#'       (`focus_status`: "Foco activo", "Foco persistente", "Foco inactivo").}
#'     \item{summary}{data frame with the number of cases, links, chains and
#'       foci, and the foci by status (`active`, `persistent`, `inactive`).}
#'     \item{area}{sf (EPSG:4326) with the state or locality polygon(s) used
#'       to select the cases (NULL when `cve_edo = NULL`).}
#'   }
#'
#' @seealso [mp_active_foci()], `denhotspots::transmission_chains_map()`,
#'   `denhotspots::knox_test()`
#'
#' @export
#' @author Felipe Antonio Dzul Manzanilla \email{felipe.dzul.m@gmail.com}
#'
#' @examples
#' \dontrun{
#' x <- subset(denhotspots::sim_dengue, ANO == 2024)
#' res <- mp_graph_foci(geocoded_dataset = x,
#'                      cve_edo = "14",
#'                      locality = c("Guadalajara", "Zapopan",
#'                                   "Tlaquepaque", "Tonala"),
#'                      case_status = c(1, 2),
#'                      spatial_scale = 400,
#'                      temporal_scale = 21,
#'                      active_transmission_days = 28,
#'                      min_cases = 3,
#'                      buffer_m = 200,
#'                      map_engine = "mapgl")
#' res$summary
#' table(res$foci$focus_status)
#' }
mp_graph_foci <- function(geocoded_dataset,
                          cve_edo = NULL,
                          locality = NULL,
                          case_status = c(1, 2),
                          spatial_scale = 400,
                          temporal_scale = 21,
                          active_transmission_days = 28,
                          min_cases = 3,
                          buffer_m = 200,
                          area_method = c("hull", "circles"),
                          ref_date = NULL,
                          map_engine = c("mapgl", "leaflet", "mapview"),
                          print_map = TRUE,
                          status_col = "ESTATUS_CASO",
                          lon = "long",
                          lat = "lat",
                          onset = "FEC_INI_SIGNOS_SINT",
                          crs = 6372,
                          ...){

    # Step 0. checks and abbreviations ####
    dots <- list(...)
    if("ds" %in% names(dots)) spatial_scale  <- dots$ds
    if("dt" %in% names(dots)) temporal_scale <- dots$dt
    dots$ds <- NULL
    dots$dt <- NULL
    if(length(dots) > 0){
        stop("unused argument(s): ", paste(names(dots), collapse = ", "))
    }
    map_engine <- match.arg(map_engine)
    area_method <- match.arg(area_method)
    rlang::check_installed(if(map_engine == "mapview") c("mapview", "leaflet") else map_engine,
                           reason = paste0("to draw the map with map_engine = \"",
                                           map_engine, "\"."))
    aw <- active_transmission_days

    # Step 1. state or locality ####
    if(is.null(cve_edo)){
        area <- NULL
    } else if(is.null(locality)){
        area <- rgeomex::rgeomex_load("AGEE_inegi19_mx", cve_edo = cve_edo)
    } else {
        area <- rgeomex::extract_locality(cve_edo = cve_edo, locality = locality)
    }
    if(!is.null(area)){
        area <- area |>
            sf::st_transform(crs = 4326) |>
            sf::st_make_valid()
    }

    # Step 2. cases of the area, projected to metres ####
    x <- as.data.frame(geocoded_dataset)
    if(!is.null(case_status)){
        codes <- c(probable = 1, confirmed = 2, confirmado = 2,
                   discarded = 3, descartado = 3)
        cs <- tolower(as.character(case_status))
        cs <- ifelse(cs %in% names(codes), codes[cs], suppressWarnings(as.numeric(cs)))
        if(anyNA(cs) || !all(cs %in% 1:3)){
            stop("case_status must be 1/probable, 2/confirmed or 3/discarded", call. = FALSE)
        }
        if(!status_col %in% names(x)){
            stop("column ", status_col, " not found; use status_col or case_status = NULL",
                 call. = FALSE)
        }
        x <- x[as.numeric(x[[status_col]]) %in% cs, ]
    }
    x <- x[!is.na(x[[lon]]) & !is.na(x[[lat]]) & !is.na(x[[onset]]), ]
    x$onset <- as.Date(x[[onset]])
    pts <- sf::st_as_sf(x, coords = c(lon, lat), crs = 4326, remove = FALSE)
    if(!is.null(area)) pts <- pts[area, ]
    if(nrow(pts) == 0) stop("There are no geocoded cases in the area.", call. = FALSE)
    ref_date <- if(is.null(ref_date)) max(pts$onset) else as.Date(ref_date)
    pts <- pts[pts$onset <= ref_date, ] |>
        sf::st_transform(crs = crs)
    n <- nrow(pts)

    # Step 3. links: pairs <= spatial_scale metres and <= temporal_scale days ####
    nb <- sf::st_is_within_distance(pts, pts, dist = spatial_scale)
    i <- rep(seq_len(n), lengths(nb))
    j <- unlist(nb, use.names = FALSE)
    keep <- i < j
    i <- i[keep]
    j <- j[keep]
    tt <- as.numeric(pts$onset)
    close <- abs(tt[i] - tt[j]) <= temporal_scale
    i <- i[close]
    j <- j[close]

    # Step 4. graph and connected components (chains) ####
    g <- igraph::make_empty_graph(n = n, directed = FALSE) |>
        igraph::add_edges(as.vector(rbind(i, j)))
    pts$chain <- igraph::components(g)$membership

    # Step 5. foci: chains with >= min_cases cases ####
    size <- table(pts$chain)
    big <- as.integer(names(size)[size >= min_cases])
    pts$focus <- ifelse(pts$chain %in% big,
                        match(pts$chain, sort(big)), NA_integer_)

    # Step 6. summary and status of each focus ####
    # window of active transmission: the aw days up to ref_date (both included)
    win_ini <- ref_date - aw + 1
    foci_tab <- sf::st_drop_geometry(pts[!is.na(pts$focus), ]) |>
        dplyr::group_by(focus) |>
        dplyr::summarise(n_cases = dplyr::n(),
                         first_onset = min(onset),
                         last_onset = max(onset),
                         .groups = "drop") |>
        dplyr::mutate(duration_days = as.numeric(last_onset - first_onset) + 1,
                      # has cases in the window of active transmission, and
                      # started in it
                      cases_in_window = last_onset >= win_ini,
                      started_in_window = first_onset >= win_ini,
                      focus_status = dplyr::case_when(
                          cases_in_window & started_in_window ~ "Foco activo",
                          cases_in_window ~ "Foco persistente",
                          TRUE ~ "Foco inactivo"))

    # Step 7. control area of each focus: convex hull or circles, plus ####
    #         spatial_scale (flight range of the mosquito) and buffer_m
    if(length(big) > 0){
        fp <- pts[!is.na(pts$focus), ]
        hulls <- if(area_method == "hull"){
            fp |>
                dplyr::group_by(focus) |>
                dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop") |>
                sf::st_convex_hull() |>
                sf::st_buffer(dist = spatial_scale + buffer_m)
        } else {
            fp |>
                sf::st_buffer(dist = spatial_scale + buffer_m) |>
                dplyr::group_by(focus) |>
                dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop")
        }
        foci <- dplyr::left_join(hulls, foci_tab, by = "focus") |>
            sf::st_transform(crs = 4326)
    } else {
        foci <- NULL
    }

    # Step 8. links as lines ####
    xy <- sf::st_coordinates(pts)
    lines <- lapply(seq_along(i), function(k) {
        sf::st_linestring(rbind(xy[i[k], ], xy[j[k], ]))
    })
    links <- sf::st_sf(case_a = i, case_b = j,
                       distance_m = as.numeric(sf::st_distance(pts[i, ], pts[j, ],
                                                               by_element = TRUE)),
                       time_days = abs(tt[i] - tt[j]),
                       geometry = sf::st_sfc(lines, crs = crs)) |>
        sf::st_transform(crs = 4326)

    # Step 9. cases with their focus status ####
    pts <- dplyr::left_join(pts, foci_tab[, c("focus", "focus_status")], by = "focus") |>
        dplyr::mutate(focus_status = ifelse(is.na(focus), "isolated or small chain", focus_status)) |>
        sf::st_transform(crs = 4326)

    summary <- data.frame(ref_date = ref_date,
                          spatial_scale = spatial_scale,
                          temporal_scale = temporal_scale,
                          active_transmission_days = aw,
                          case_status = if(is.null(case_status)) "all" else
                              paste(sort(unique(cs)), collapse = ","),
                          cases = n, links = length(i),
                          chains = length(size),
                          foci = length(big),
                          active = sum(foci_tab$focus_status == "Foco activo"),
                          persistent = sum(foci_tab$focus_status == "Foco persistente"),
                          inactive = sum(foci_tab$focus_status == "Foco inactivo"),
                          cases_in_foci = sum(!is.na(pts$focus)))

    # Step 10. map ####
    # only the foci, their links and their cases, so that the map stays light
    est <- c("Foco activo", "Foco persistente", "Foco inactivo")
    lab <- est
    col_est <- stats::setNames(c("#D7191C", "#FDAE61", "#969696"), est)
    cases_f <- pts[!is.na(pts$focus), ]
    st_f <- as.numeric(cases_f[[status_col]])
    cases_f <- cases_f |>
        dplyr::mutate(estado = lab[match(focus_status, est)],
                      popup = paste0("<b>Caso del foco ", focus, "</b> (",
                                     tolower(estado), ")",
                                     "<br>Inicio de s\u00edntomas: ", onset,
                                     "<br>", ifelse(st_f == 2, "Confirmado",
                                             ifelse(st_f == 3, "Descartado", "Probable"))))
    links_f <- links[!is.na(pts$focus[i]), ] |>
        dplyr::mutate(focus_status = pts$focus_status[i[!is.na(pts$focus[i])]])
    if(!is.null(foci)){
        foci_map <- foci |>
            dplyr::mutate(estado = lab[match(focus_status, est)],
                          popup = paste0("<b>Foco ", focus, "</b> (", tolower(estado), ")",
                                         "<br>Casos: ", n_cases,
                                         "<br>Inicio: ", first_onset, " a ", last_onset,
                                         "<br>Duraci\u00f3n: ", duration_days, " d\u00edas"))
    }

    basemaps <- list(
        "Esri Dark Gray"  = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "Esri Light Gray" = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "OpenStreetMap"   = list(tiles = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
                                 attribution = "&copy; OpenStreetMap contributors"),
        "World Imagery"   = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "OpenTopoMap"     = list(tiles = "https://a.tile.opentopomap.org/{z}/{x}/{y}.png",
                                 attribution = "&copy; OpenStreetMap contributors, SRTM | &copy; OpenTopoMap (CC-BY-SA)"))

    lay <- c("L\u00edmite del \u00e1rea", "Focos (\u00e1rea de control)",
             "Enlaces", "Casos en focos")
    has <- c(!is.null(area), !is.null(foci), nrow(links_f) > 0, nrow(cases_f) > 0)
    names(has) <- lay

    # legends, one per layer, shown and hidden with their layer
    # the three states are always shown, so that a missing colour tells that
    # there is no focus in that state
    present <- est
    legs <- list(
        list(lay = lay[2],
             title = paste0("Focos al ", format(ref_date, "%d/%m/%Y"),
                            "<br>(activos: ", aw, " d\u00edas)"),
             values = lab[match(present, est)],
             colors = unname(col_est[present])),
        list(lay = lay[4],
             title = "Casos en focos",
             values = lab[match(present, est)],
             colors = unname(col_est[present])))
    legs <- legs[c(has[2], has[4])]

    # extent of the map and bounds of the home button ("." as decimal mark)
    bb <- as.numeric(sf::st_bbox(if(!is.null(area)) area else pts))
    bb_js <- paste0("[", as.character(bb[2]), ", ", as.character(bb[1]), "], [",
                    as.character(bb[4]), ", ", as.character(bb[3]), "]")

    # Step 10.1. mapgl (MapLibre) ####
    if(map_engine == "mapgl"){
        m <- mapgl::maplibre(style = "https://tiles.openfreemap.org/styles/positron",
                             bounds = bb, projection = "mercator")
        for(nm in names(basemaps)){
            m <- m |>
                mapgl::add_raster_source(id = paste0("src_", nm),
                                         tiles = basemaps[[nm]]$tiles, tileSize = 256,
                                         attribution = basemaps[[nm]]$attribution) |>
                mapgl::add_raster_layer(id = nm, source = paste0("src_", nm),
                                        visibility = "none")
        }
        ids <- c("area-borde", "focos-fill", "enlaces", "casos")
        if(has[1]) m <- m |>
            mapgl::add_source(id = "area", data = sf::st_geometry(area) |> sf::st_sf()) |>
            mapgl::add_line_layer(id = ids[1], source = "area",
                                  line_color = "#444444", line_width = 1.2)
        if(has[2]) m <- m |>
            mapgl::add_source(id = "focos", data = foci_map |>
                                  dplyr::select(focus_status, popup)) |>
            mapgl::add_fill_layer(id = ids[2], source = "focos",
                                  fill_color = mapgl::match_expr(column = "focus_status",
                                                                 values = est,
                                                                 stops = unname(col_est),
                                                                 default = "#969696"),
                                  fill_opacity = 0.3, fill_outline_color = "#444444",
                                  popup = "popup")
        if(has[3]) m <- m |>
            mapgl::add_source(id = "enlaces", data = links_f |>
                                  dplyr::select(focus_status)) |>
            mapgl::add_line_layer(id = ids[3], source = "enlaces", line_width = 1,
                                  line_color = mapgl::match_expr(column = "focus_status",
                                                                 values = est,
                                                                 stops = unname(col_est),
                                                                 default = "#969696"))
        if(has[4]) m <- m |>
            mapgl::add_source(id = "casos", data = cases_f |>
                                  dplyr::select(focus_status, popup)) |>
            mapgl::add_circle_layer(id = ids[4], source = "casos",
                                    circle_radius = mapgl::interpolate(property = "zoom",
                                                                       values = c(10, 14, 18),
                                                                       stops = c(2.5, 4, 8)),
                                    circle_color = mapgl::match_expr(column = "focus_status",
                                                                     values = est,
                                                                     stops = unname(col_est),
                                                                     default = "#969696"),
                                    circle_stroke_color = "white",
                                    circle_stroke_width = 0.8, popup = "popup")
        # one legend per layer (layer_id: one id per legend)
        for(k in seq_along(legs)){
            m <- mapgl::add_categorical_legend(m,
                                               legend_title = legs[[k]]$title,
                                               values = legs[[k]]$values,
                                               colors = legs[[k]]$colors,
                                               patch_shape = "circle",
                                               position = "top-left",
                                               layer_id = ids[match(legs[[k]]$lay, lay)],
                                               draggable = TRUE,
                                               add = k > 1)
        }
        m <- m |>
            # zoom, fullscreen and home buttons at the top left, left of the legends
            mapgl::add_navigation_control(position = "top-left") |>
            mapgl::add_fullscreen_control(position = "top-left") |>
            mapgl::add_reset_control(position = "top-left") |>
            mapgl::add_globe_control() |>
            mapgl::add_scale_control(position = "bottom-left") |>
            mapgl::add_layers_control(
                position = "top-right", collapsible = TRUE,
                layers = c(as.list(stats::setNames(names(basemaps), names(basemaps))),
                           stats::setNames(as.list(ids[has]), lay[has])))
        # layers control: wider only when it is open (closed, only its icon),
        # with a scroll bar when the list is longer than the map; legends of the top left 40 px from the edge (right of the
        # buttons), also when the first one is hidden
        m <- htmlwidgets::prependContent(m, htmltools::tags$style(htmltools::HTML(
            ".layers-control.open {width: 180px !important;}
             .layers-control.collapsible.open .layers-list {
                 max-height: calc(100vh - 140px) !important; overflow-y: auto;}
             .mapboxgl-legend.top-left:is(.top-left, #mapgl-no-id) {left: 40px;}")))
    }

    # Step 10.2. leaflet and mapview: same basemaps, layers, colours and legends ####
    add_style <- function(lf){
        for(nm in names(basemaps)){
            lf <- leaflet::addTiles(lf, urlTemplate = basemaps[[nm]]$tiles,
                                    attribution = basemaps[[nm]]$attribution,
                                    group = nm)
        }
        # home: back to the extent of the area (below the zoom, above the legends)
        lf <- leaflet::addEasyButton(lf, leaflet::easyButton(
            icon = "fa-home", title = "Extensi\u00f3n del \u00e1rea",
            position = "topleft",
            onClick = htmlwidgets::JS(paste0(
                "function(btn, map){ map.fitBounds([", bb_js, "]); }"))))
        for(k in seq_along(legs)){
            lf <- leaflet::addLegend(lf, position = "topleft",
                                     colors = legs[[k]]$colors,
                                     labels = legs[[k]]$values,
                                     title = legs[[k]]$title,
                                     opacity = 1, group = legs[[k]]$lay)
        }
        lf <- lf |>
            leaflet::hideGroup(setdiff(names(basemaps), "Esri Light Gray")) |>
            leaflet::addScaleBar(position = "bottomleft") |>
            leaflet::addLayersControl(baseGroups = names(basemaps),
                                      overlayGroups = lay[has],
                                      position = "topright",
                                      options = leaflet::layersControlOptions(collapsed = TRUE))
        if(requireNamespace("leaflet.extras", quietly = TRUE)){
            lf <- leaflet.extras::addFullscreenControl(lf, position = "topleft")
        }
        # semi-transparent legends, as in mapgl
        htmlwidgets::prependContent(lf, htmltools::tags$style(htmltools::HTML(
            ".leaflet .info.legend {background: rgba(255, 255, 255, 0.5);}")))
    }
    # layers coloured by status are drawn with leaflet in both engines, with
    # the colour of each feature given directly
    add_layers <- function(lf){
        if(has[2]) lf <- leaflet::addPolygons(lf, data = foci_map,
                                              fillColor = unname(col_est[foci_map$focus_status]),
                                              fillOpacity = 0.3, color = "#444444",
                                              weight = 1, popup = ~popup, group = lay[2])
        if(has[3]) lf <- leaflet::addPolylines(lf, data = links_f, weight = 1, opacity = 0.9,
                                               color = unname(col_est[links_f$focus_status]),
                                               group = lay[3])
        if(has[4]) lf <- leaflet::addCircleMarkers(lf, data = cases_f, radius = 4,
                                                   fillColor = unname(col_est[cases_f$focus_status]),
                                                   fillOpacity = 1, color = "white", weight = 0.8,
                                                   popup = ~popup, group = lay[4])
        lf
    }

    if(map_engine == "leaflet"){
        m <- leaflet::leaflet()
        if(has[1]) m <- leaflet::addPolygons(m, data = area, fill = FALSE,
                                             color = "#444444", weight = 1.2,
                                             group = lay[1])
        m <- m |>
            add_layers() |>
            add_style() |>
            leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4])
    }

    if(map_engine == "mapview"){
        m <- if(has[1]){
            mapview::mapview(sf::st_geometry(area) |> sf::st_sf(), alpha.regions = 0,
                             color = "#444444", lwd = 1.2, layer.name = lay[1],
                             map.types = "Esri.WorldGrayCanvas", legend = FALSE,
                             homebutton = FALSE, popup = FALSE, label = FALSE)
        } else {
            mapview::mapview(map.types = "Esri.WorldGrayCanvas")
        }
        m@map <- add_layers(m@map)
        # remove the layers control, scale bar and home button of mapview,
        # so that the map has only the controls of the common style
        m@map$x$calls <- Filter(function(cl) !cl$method %in% c("addLayersControl",
                                                               "addScaleBar",
                                                               "addHomeButton"),
                                m@map$x$calls)
        m@map <- add_style(m@map) |>
            leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4])
    }

    message(summary$foci, " foci (", summary$active, " active, ",
            summary$persistent, " persistent, ", summary$inactive,
            " inactive) from ", n, " cases and ",
            length(i), " links (", spatial_scale, " m, ", temporal_scale,
            " days); active window: ", aw, " days to ", ref_date, ".")
    if(print_map) print(m)

    # Step 11. return the results ####
    multi_return <- function() {
        invisible(list("map" = m,
                       "cases" = pts,
                       "links" = links,
                       "foci" = foci,
                       "foci_table" = as.data.frame(foci_tab),
                       "summary" = summary,
                       "area" = area))
    }
    multi_return()
}
