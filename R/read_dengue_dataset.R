#' read_dengue_dataset
#'
#' Read the dengue dataset of [SINAVE](https://www.sinave.gob.mx/)
#'
#' @param path is the path of dengue dataset.
#' @param spatial_resolution is the spatial resolution or the administrative level. The values are country, state and municipality.
#' @param des_edo_res is a string for define the state in uppercase.
#' @param des_mpo_res is a string for define the municipality in uppercase.
#' @param case_status case status (SINAVE `ESTATUS_CASO`): 1 probable, 2 confirmado, 3 descartado.
#' @param ... deprecated argument names, still accepted: `status_caso` (now
#'   `case_status`).
#'
#' @return a data.table object.
#' @export
#'
#' @author Felipe Antonio Dzul Manzanilla \email{felipe.dzul.m@gmail.com}
#' @examples
#' \dontrun{
#' read_dengue_dataset(path = "DENGUE2_.txt",
#'                     spatial_resolution = "state",
#'                     des_edo_res = "NUEVO LEON",
#'                     case_status = c(1, 2))
#' }
read_dengue_dataset <- function(path, spatial_resolution, case_status, des_edo_res = NULL, des_mpo_res = NULL, ...){
    # deprecated argument names (homogenised names, 22 Dec 2026)
    dots <- list(...)
    if("status_caso" %in% names(dots)){
        warning("'status_caso' is deprecated; use 'case_status'.", call. = FALSE)
        case_status <- dots$status_caso
        dots$status_caso <- NULL
    }
    if(length(dots) > 0){
        stop("unused argument(s): ", paste(names(dots), collapse = ", "))
    }
    vect_cols <- c("FOL_ID","VEC_ID","IDE_EDA_ANO", "IDE_SEX",
                   "DES_CAL","IDE_CAL", "NUM_EXT", "NUM_INT",
                   "IDE_COL", "IDE_CP",
                   "CVE_LOC_RES", "DES_LOC_RES", "CVE_MPO_RES", "DES_MPO_RES",
                   "DES_JUR_RES", "CVE_EDO_RES", "DES_EDO_RES",
                   "CVE_LOC_REP", "DES_LOC_REP", "CVE_MPO_REP", "DES_MPO_REP",
                   "DES_JUR_REP", "CVE_EDO_REP", "DES_EDO_REP",
                   "ESTATUS_CASO", "CVE_DIAG_PROBABLE", "DES_DIAG_PROBABLE", "DES_DIAG_FINAL",
                   "FEC_INI_SIGNOS_SINT", "ANO", "SEM",
                   #"RESULTADO_NS1", "RESULTADO_IGM", "RESULTADO_IGG",
                   #"RESULTADO_PCR", "RESULTADO_IGMC", "RESULTADO_MAC",
                   "MANEJO",
                   "DES_INS_UNIDAD", "DENGUE_SER_TRIPLEX","FEC_INGRESO")


    if(spatial_resolution == "country"){

        data.table::fread(path,
                          header = TRUE,
                          quote = "",
                          select = vect_cols,
                          fill = TRUE,
                          encoding = "Latin-1") |>
            dplyr::filter(!DES_EDO_RES %in% c("OTROS PAISES",
                                              "OTROS PAISES DE LATINOAMERICA",
                                              "ESTADOS UNIDOS DE NORTEAMERICA")) |>
            dplyr::filter(ESTATUS_CASO %in% c(case_status))

    } else if(spatial_resolution == "state"){

        data.table::fread(path,
                          header = TRUE,
                          quote = "",
                          select = vect_cols,
                          fill = TRUE,
                          encoding = "Latin-1") |>
            dplyr::filter(!DES_EDO_RES %in% c("OTROS PAISES",
                                              "OTROS PAISES DE LATINOAMERICA",
                                              "ESTADOS UNIDOS DE NORTEAMERICA")) |>
            dplyr::filter(ESTATUS_CASO %in% c(case_status)) |>
            dplyr::filter(DES_EDO_RES %in% c(des_edo_res))

    } else if(spatial_resolution == "municipality"){

        data.table::fread(path,
                          header = TRUE,
                          quote = "",
                          select = vect_cols,
                          fill = TRUE,
                          encoding = "Latin-1") |>
            dplyr::filter(!DES_EDO_RES %in% c("OTROS PAISES",
                                              "OTROS PAISES DE LATINOAMERICA",
                                              "ESTADOS UNIDOS DE NORTEAMERICA")) |>
            dplyr::filter(ESTATUS_CASO %in% c(case_status)) |>
            dplyr::filter(DES_EDO_RES %in% c(des_edo_res)) |>
            dplyr::filter(DES_MPO_RES %in% c(des_mpo_res))
    } else{

    }


}
