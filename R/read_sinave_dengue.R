#' read_sinave_dengue
#'
#' Read the dengue dataset of [SINAVE](https://www.sinave.gob.mx/)
#' (annual txt files from 2016 onwards) and return it in a common format,
#' whatever the year of the file.
#'
#' @param path is the path of dengue dataset.
#' @param spatial_resolution is the spatial resolution or the administrative level. The values are country, state and municipality.
#' @param case_status case status: 1 probable, 2 confirmed and 3 discarded. Use `2` for confirmed cases and `c(1, 2)` for probable plus confirmed cases.
#' @param state_code code of the reporting state (column CVE_EDO_REP), e.g. 19 or "19".
#' @param municipality_code code of the reporting municipality (column CVE_MPO_REP), e.g. 39 or "039".
#'
#' @details The columns of the SINAVE files change between years. The function
#' reads only the columns present in the file and adds the missing ones as `NA`.
#' The serotype is harmonised in the column `SEROTYPE` (1 to 4 = DENV1 to DENV4):
#' first value from 1 to 4 in `RESULTADO_PCR` (2016-2017), then
#' `DENGUE_SER_TRIPLEX` (2017 onwards), then `DENGUE_SER_NS1` (2020 onwards);
#' other codes are `NA`. `SEROTYPE_CONFLICT` is `TRUE` when two of these
#' columns give different serotypes. `FEC_INI_SIGNOS_SINT` is returned as a date.
#'
#' @return a data.table object.
#' @export
#'
#' @author Felipe Antonio Dzul Manzanilla \email{felipe.dzul.m@gmail.com}
#' @examples
#' \dontrun{
#' # probable plus confirmed cases reported in Nuevo Leon (state 19)
#' read_sinave_dengue(path = "DENGUE2_.txt",
#'                     spatial_resolution = "state",
#'                     state_code = 19,
#'                     case_status = c(1, 2))
#' }
read_sinave_dengue <- function(path,
                                spatial_resolution = c("country", "state", "municipality"),
                                case_status,
                                state_code = NULL,
                                municipality_code = NULL){

    # Step 1. check the arguments ####
    spatial_resolution <- match.arg(spatial_resolution)
    if (spatial_resolution %in% c("state", "municipality") && is.null(state_code)) {
        stop("state_code is required for spatial_resolution = 'state' or 'municipality'")
    }
    if (spatial_resolution == "municipality" && is.null(municipality_code)) {
        stop("municipality_code is required for spatial_resolution = 'municipality'")
    }

    # Step 2. columns of the common format ####
    cols_common <- c("FOL_ID","VEC_ID","IDE_EDA_ANO", "IDE_SEX",
                   "DES_CAL","IDE_CAL", "NUM_EXT", "NUM_INT",
                   "IDE_COL", "IDE_CP",
                   "CVE_LOC_RES", "DES_LOC_RES", "CVE_MPO_RES", "DES_MPO_RES",
                   "DES_JUR_RES", "CVE_EDO_RES", "DES_EDO_RES",
                   "CVE_LOC_REP", "DES_LOC_REP", "CVE_MPO_REP", "DES_MPO_REP",
                   "DES_JUR_REP", "CVE_EDO_REP", "DES_EDO_REP",
                   "ESTATUS_CASO", "CVE_DIAG_PROBABLE", "DES_DIAG_PROBABLE", "DES_DIAG_FINAL",
                   "FEC_INI_SIGNOS_SINT", "ANO", "SEM",
                   "MANEJO",
                   "DES_INS_UNIDAD", "FEC_INGRESO",
                   "RESULTADO_PCR", "DENGUE_SER_TRIPLEX", "DENGUE_SER_NS1")

    # Step 3. read only the columns present in the file ####
    header <- names(data.table::fread(path, nrows = 0, quote = "", encoding = "Latin-1"))
    x <- data.table::fread(path,
                           header = TRUE,
                           quote = "",
                           select = base::intersect(cols_common, header),
                           fill = TRUE,
                           encoding = "Latin-1",
                           colClasses = "character")

    # Step 4. add the missing columns as NA ####
    missing_cols <- base::setdiff(cols_common, names(x))
    for (cl in missing_cols) data.table::set(x, j = cl, value = NA_character_)
    data.table::setcolorder(x, cols_common)

    # Step 5. filter the cases ####
    x <- x |>
        # keep residents of Mexico: state codes 1 to 32 (codes above 32 are other countries)
        dplyr::filter(suppressWarnings(as.integer(CVE_EDO_RES)) %in% 1:32) |>
        dplyr::filter(suppressWarnings(as.integer(ESTATUS_CASO)) %in% case_status)

    if (spatial_resolution %in% c("state", "municipality")) {
        x <- x |>
            dplyr::filter(suppressWarnings(as.integer(CVE_EDO_REP)) %in% as.integer(state_code))
    }
    if (spatial_resolution == "municipality") {
        x <- x |>
            dplyr::filter(suppressWarnings(as.integer(CVE_MPO_REP)) %in% as.integer(municipality_code))
    }

    # Step 6. harmonised serotype, onset date and integer columns ####
    sero <- function(v){
        v <- suppressWarnings(as.integer(v))
        ifelse(v %in% 1:4, v, NA_integer_)
    }
    x |>
        dplyr::mutate(SEROTYPE = dplyr::coalesce(sero(RESULTADO_PCR),
                                                 sero(DENGUE_SER_TRIPLEX),
                                                 sero(DENGUE_SER_NS1)),
                      SEROTYPE_CONFLICT =
                          (!is.na(sero(RESULTADO_PCR)) & !is.na(sero(DENGUE_SER_TRIPLEX)) &
                               sero(RESULTADO_PCR) != sero(DENGUE_SER_TRIPLEX)) |
                          (!is.na(sero(DENGUE_SER_TRIPLEX)) & !is.na(sero(DENGUE_SER_NS1)) &
                               sero(DENGUE_SER_TRIPLEX) != sero(DENGUE_SER_NS1)) |
                          (!is.na(sero(RESULTADO_PCR)) & !is.na(sero(DENGUE_SER_NS1)) &
                               sero(RESULTADO_PCR) != sero(DENGUE_SER_NS1)),
                      FEC_INI_SIGNOS_SINT = lubridate::as_date(
                          lubridate::parse_date_time(FEC_INI_SIGNOS_SINT,
                                                     orders = c("dmy", "ymd", "dmy HMS", "ymd HMS"),
                                                     quiet = TRUE)),
                      dplyr::across(c(ESTATUS_CASO, ANO, SEM, IDE_EDA_ANO),
                                    ~ suppressWarnings(as.integer(.x))))
}
