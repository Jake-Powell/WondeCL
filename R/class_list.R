#' Extract a subject-specific class list from Wonde API data
#'
#' @param WondeData List of school-level data as returned by
#'   \code{get_secondary_school_student_data()}.
#' @param schools Data frame of school metadata containing at least \code{id}, \code{name}, and \code{urn}.
#' @param maths_names Character vector of subject names to match (used when
#'   \code{GetMathBySubject = TRUE}).
#' @param maths_desc_names Character vector of text fragments to match in class
#'   descriptions (used when \code{GetMathByClassDescription = TRUE}).
#' @param year_pattern Character or numeric pattern used to match student year codes
#'   (e.g., `"7"` for Year 7 or `"8"` for Year 8).
#' @param verbose Logical; if \code{TRUE}, prints progress.
#' @param schools_id_column Character string specifying the column
#'   in the supplied schools data frame containing the school
#'   identifiers used to link schools to their Wonde extracts.
#'
#' @return A data frame combining all matched student, class, and teacher information
#'   across schools, or \code{NULL} if no valid data are found.
#'
#' @examplesIf FALSE
#' class_list_df <- extract_class_list(
#'   WondeData = WondeData,
#'   schools = schools,
#'   secondary = secondary,
#'   maths_names = c("Mathematics", "Maths"),
#'   maths_desc_names = c("MATH", "NUMERACY"),
#'   year_pattern = "7"
#' )
#'
#' @export
extract_class_list <- function(WondeData,
                               schools,
                               maths_names,
                               maths_desc_names,
                               year_pattern,
                               verbose = TRUE,
                               schools_id_column = 'EstablishmentID') {
  
  issue_list <- data.frame(matrix(nrow = 0, ncol = 4),
                           stringsAsFactors = FALSE)
  names(issue_list) <- c("Index", "URN", "SchoolName", "Issue")
  
  out_list <- pbapply::pblapply(seq_along(WondeData), function(index) {
    if (verbose) message("Processing index ", index)
    
    ID <- names(WondeData)[index]
    URN_school <- schools$URN[match(ID, schools[[schools_id_column]])]
    school_name <- schools$name[match(ID, schools[[schools_id_column]])]
    school_data <- WondeData[[index]]
    
    # ----------------------------------------------------------
    # 1. Basic checks
    # ----------------------------------------------------------
    if (is.null(school_data$student)) {
      warning("Index ", index, " (", URN_school, "): Missing student data.")
      issue_list[nrow(issue_list) + 1, ] <<- c(index, URN_school, school_name, "Missing student data")
      return(NULL)
    }
    
    student <- school_data$student
    
    StudentId <- get_student_ids_target_year(
      school_data,
      year_codes_target = year_pattern,
      type = "grepl"
    )
    
    yr_students <- student[student$id %in% StudentId, ]
    
    if (nrow(yr_students) == 0) {
      warning(
        "Index ", index, " (", URN_school,
        "): No students match year pattern '", year_pattern, "'."
      )
      
      issue_list[nrow(issue_list) + 1, ] <<- c(
        index,
        URN_school,
        school_name,
        paste0("No students matching year pattern ", year_pattern)
      )
      
      return(NULL)
    }
    
    # ----------------------------------------------------------
    # 2. Extract student details
    # ----------------------------------------------------------
    est_id = names(WondeData)[index]
    urn = URN_school
    s_wonde_id <- unique(yr_students$id)
    sfn <- as.character(yr_students$forename)
    sln <- as.character(yr_students$surname)
    est_wonde_id <- as.character(yr_students$school_id)
    est_wonde_name <- as.character(yr_students$school_name)
    # EstablishmentNumber <- as.character(yr_students$school_establishment_number)
    est_wonde_urn <- as.character(yr_students$school_urn)
    dob <- stringr::str_extract(yr_students$date_of_birth.date, "[0-9]{4}-[0-9]{2}-[0-9]{2}")
    
    # Education details (UPN)
    ed_details <- school_data$education_details
    upn <- if (!is.null(ed_details)) {
      ed_details$education_details.data.upn[match(StudentId, ed_details$id)]
    } else {
      NA
    }
    
    student_df <- data.frame(
      est_id,urn, est_wonde_id, est_wonde_name, #EstablishmentNumber,
      est_wonde_urn,
      s_wonde_id, sfn, sln, dob, upn,
      stringsAsFactors = FALSE
    )
    
    # ----------------------------------------------------------
    # 3. Class and subject extraction
    # ----------------------------------------------------------
    school_info <- as.data.frame(schools[which(schools$URN == URN_school), ])
    class <- school_data$students_classes
    
    if (is.null(class)) {
      issue_list[nrow(issue_list) + 1, ] <<- c(index, URN_school, school_name, "Missing class data")
      return(student_df)
    }
    
    yr_class <- class[class$id %in% StudentId, ]
    
    # Determine method of finding subject
    if (isTRUE(school_info$GetSubjectByCode)) {
      subject_ids <- school_data$subjects$id[
        which(toupper(school_data$subjects$name) %in% toupper(maths_names))
      ]
      yr_class <- yr_class[yr_class$classes.data__subject %in% subject_ids, ]
      
    } else if (isTRUE(school_info$GetSubjectByClassDescription |> as.logical())) {
      yr_class <- yr_class[
        grep(paste0(toupper(maths_desc_names), collapse = "|"),
             toupper(yr_class$classes.data__description)), ]
      
    } else {
      warning("Index ", index, " (URN: ", URN_school, "): Neither GetSubjectByCode nor GetSubjectByClassDescription is TRUE.")
      issue_list[nrow(issue_list) + 1, ] <<- c(index, URN_school, school_name,
                                               "Neither subject nor class description match settings TRUE")
      return(NULL)
    }
    
    # ----------------------------------------------------------
    # 4. Check for missing students in classes
    # ----------------------------------------------------------
    if (!all(StudentId %in% yr_class$id)) {
      warning("Index ", index, " (URN: ", URN_school, "): Not all students have a class match.")
      issue_list[nrow(issue_list) + 1, ] <<- c(index, URN_school, school_name,
                                               "Not all students have a class match")
    }
    
    # ----------------------------------------------------------
    # 5. Ensure required fields exist
    # ----------------------------------------------------------
    wanted_fields <- c(
      "id", "classes.data__id", "classes.data__name",
      "classes.data__employees.data__id",
      "classes.data__employees.data__surname",
      "classes.data__employees.data__forename",
      "classes.data__employees.data__meta.is_main_teacher"
    )
    missing <- setdiff(wanted_fields, names(yr_class))
    if (length(missing) > 0) {
      warning("Index ", index, " (URN: ", URN_school, "): Missing fields -> ",
              paste(missing, collapse = ", "))
      issue_list[nrow(issue_list) + 1, ] <<- c(index, URN_school, school_name,
                                               paste("Missing fields:", paste(missing, collapse = ", ")))
      wanted_fields <- setdiff(wanted_fields, missing)
    }
    yr_class <- yr_class[wanted_fields]
    
    # ----------------------------------------------------------
    # 6. Add teacher names and clean names
    # ----------------------------------------------------------
    if (all(c("classes.data__employees.data__forename", "classes.data__employees.data__surname") %in% names(yr_class))) {
      yr_class$t_full <- paste(
        yr_class$classes.data__employees.data__forename,
        yr_class$classes.data__employees.data__surname
      )
    }
    
    rename_map <- c(
      "id" = "ID",
      "classes.data__id" = "c_wonde_id",
      "classes.data__name" = "c_wonde_name",
      "classes.data__employees.data__id" = "t_wonde_ID",
      "classes.data__employees.data__surname" = "tln",
      "classes.data__employees.data__forename" = "tfn",
      "classes.data__employees.data__meta.is_main_teacher" = "t_main"
    )
    names(yr_class) <- dplyr::recode(names(yr_class), !!!rename_map)
    yr_class <- unique(yr_class)
    
    # ----------------------------------------------------------
    # 7. Merge student and class info
    # ----------------------------------------------------------
    final_df <- dplyr::full_join(
      student_df, yr_class,
      by = dplyr::join_by(s_wonde_id == ID),
      keep = TRUE
    )
    
    return(final_df)
  })
  
  # ----------------------------------------------------------
  # 8. Combine all results
  # ----------------------------------------------------------
  names(out_list) <- names(WondeData)
  combined_df <- rbind_aggro(out_list)
  combined_df$ID = NULL
  
  attr(combined_df, "issues") <- issue_list
  combined_df = combined_df |> rename_to_configured_names()

  return(combined_df)
}

#' Extract class lists using classes or registration groups
#'
#' @description
#' Creates a class list for selected year codes from Wonde student data.
#' Uses `students_classes` or, when necessary, registration groups in
#' `students_group`. Returns the configured WondeCL column names.
#'
#' @param WondeData A named list of school-level Wonde extracts.
#' @param schools School metadata containing the key specified by
#'   `schools_id_column`, and preferably `URN`, `name`,
#'   `class_desc_target_year`, and `target_year_registration_groups`.
#' @param yearCodes Character vector of student year codes to include
#'   (matched exactly).
#' @param verbose Show progress messages.
#' @param schools_id_column Name of the school identifier column in
#'   `schools` matching the names of `WondeData`. Defaults to `"id"`.
#'
#' @return A data frame with configured student, establishment, class and
#'   teacher fields, or NULL if no student data is available. The `issues`
#'   attribute contains a data frame with `Index`, `URN`, `SchoolName`,
#'   and `Issue` columns.
#' @seealso [extract_class_list()]
#' @family class_list
#' @export
extract_class_list_classes_groups <- function(WondeData,
                                              schools,
                                              yearCodes,
                                              verbose = TRUE,
                                              schools_id_column = "id") {
  if (!is.list(WondeData) || is.null(names(WondeData)) ||
      anyNA(names(WondeData)) || any(!nzchar(names(WondeData))) ||
      anyDuplicated(names(WondeData))) {
    stop("WondeData must be a uniquely named list.", call. = FALSE)
  }
  if (!is.data.frame(schools) || !is.character(schools_id_column) ||
      length(schools_id_column) != 1L || is.na(schools_id_column) ||
      !schools_id_column %in% names(schools)) {
    stop("schools must contain schools_id_column.", call. = FALSE)
  }
  if (!is.character(yearCodes) || !length(yearCodes) || anyNA(yearCodes)) {
    stop("yearCodes must be a non-empty character vector.", call. = FALSE)
  }
  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    stop("verbose must be TRUE or FALSE.", call. = FALSE)
  }
  if (anyDuplicated(as.character(schools[[schools_id_column]]))) {
    stop("School identifiers in schools must be unique.", call. = FALSE)
  }
  
  empty_issues <- data.frame(
    Index = integer(), URN = character(), SchoolName = character(),
    Issue = character(), stringsAsFactors = FALSE
  )
  issues <- list()
  record_issue <- function(i, urn, name, detail) {
    issues[[length(issues) + 1L]] <<- data.frame(
      Index = as.integer(i), URN = as.character(urn),
      SchoolName = as.character(name), Issue = detail,
      stringsAsFactors = FALSE
    )
    if (isTRUE(verbose)) warning(detail, " (school: ", name, ")", call. = FALSE)
  }
  
  # Return a character vector of the correct length if a Wonde field is absent.
  field <- function(df, name, n = nrow(df)) {
    if (!name %in% names(df)) return(rep(NA_character_, n))
    as.character(df[[name]])
  }
  first_value <- function(x, fallback = NA_character_) {
    x <- as.character(x)
    x <- x[!is.na(x) & nzchar(trimws(x))]
    if (length(x)) x[1L] else fallback
  }
  # Both class and registration extracts are normalised here.
  normalise_memberships <- function(raw, ids, source) {
    if (is.null(raw) || !is.data.frame(raw) || !"id" %in% names(raw)) {
      return(NULL)
    }
    raw <- raw[!is.na(raw$id) & as.character(raw$id) %in% ids, , drop = FALSE]
    if (identical(source, "group")) {
      if (!"groups.data__type" %in% names(raw)) return(NULL)
      raw <- raw[!is.na(raw$groups.data__type) &
                   toupper(as.character(raw$groups.data__type)) == "REGISTRATION", , drop = FALSE]
      prefix <- "groups.data"
      name_field <- "groups.data__name"
    } else {
      prefix <- "classes.data"
      name_field <- "classes.data__code"
      # Class name is an acceptable fallback for extracts without a code.
      if (!name_field %in% names(raw)) name_field <- "classes.data__name"
    }
    if (!nrow(raw)) return(NULL)
    required <- paste0(prefix, "__id")
    if (!required %in% names(raw)) return(NULL)
    out <- data.frame(
      s_wonde_id = field(raw, "id"),
      c_wonde_id = field(raw, required),
      c_wonde_name = field(raw, name_field),
      t_wonde_ID = field(raw, paste0(prefix, "__employees.data__id")),
      tfn = field(raw, paste0(prefix, "__employees.data__forename")),
      tln = field(raw, paste0(prefix, "__employees.data__surname")),
      t_main = field(raw, paste0(prefix, "__employees.data__meta.is_main_teacher")),
      stringsAsFactors = FALSE
    )
    # Keep only actual memberships; blanks must remain unmatched students.
    out <- out[!is.na(out$c_wonde_id) & nzchar(trimws(out$c_wonde_id)), , drop = FALSE]
    if (!nrow(out)) return(NULL)
    out$t_full <- ifelse(
      is.na(out$tfn) | is.na(out$tln) |
        !nzchar(trimws(out$tfn)) | !nzchar(trimws(out$tln)),
      NA_character_, paste(out$tfn, out$tln)
    )
    out$t_main <- as.logical(out$t_main)
    out$class_name <- out$c_wonde_name
    unique(out)
  }
  
  parts <- lapply(seq_along(WondeData), function(i) {
    school_id <- names(WondeData)[i]
    meta_index <- match(school_id, as.character(schools[[schools_id_column]]))
    metadata <- if (!is.na(meta_index)) schools[meta_index, , drop = FALSE] else NULL
    metadata_field <- function(column) {
      if (is.null(metadata) || !column %in% names(metadata)) NA_character_
      else first_value(metadata[[column]])
    }
    urn <- metadata_field("URN")
    if (is.na(urn)) urn <- metadata_field("urn")
    school_name <- metadata_field("name")
    if (is.na(school_name)) school_name <- metadata_field("EST_NAME")
    if (isTRUE(verbose)) message("Processing school ", i, ": ", school_id)
    if (is.null(metadata)) {
      record_issue(i, urn, school_id, "School not found in schools metadata")
    }
    x <- WondeData[[i]]
    if (!is.list(x) || is.null(x$student) || !is.data.frame(x$student)) {
      record_issue(i, urn, school_name, "Missing student data")
      return(NULL)
    }
    student <- x$student
    if (!all(c("id", "year.data.code") %in% names(student))) {
      record_issue(i, urn, school_name, "Missing student ID or year code")
      return(NULL)
    }
    selected <- student[!is.na(student$year.data.code) &
                          as.character(student$year.data.code) %in% yearCodes &
                          !is.na(student$id), , drop = FALSE]
    selected <- selected[!duplicated(as.character(selected$id)), , drop = FALSE]
    if (!nrow(selected)) {
      record_issue(i, urn, school_name, "No students for selected year codes")
      return(NULL)
    }
    ids <- as.character(selected$id)
    education <- x$education_details
    upn <- rep(NA_character_, length(ids))
    if (is.data.frame(education) && "id" %in% names(education) &&
        "education_details.data.upn" %in% names(education)) {
      upn <- as.character(education$education_details.data.upn[
        match(ids, as.character(education$id))
      ])
    }
    students <- data.frame(
      est_id = rep(school_id, length(ids)),
      urn = rep(urn, length(ids)),
      est_wonde_id = field(selected, "school_id"),
      est_wonde_name = field(selected, "school_name"),
      est_wonde_estno = field(selected, "school_establishment_number"),
      est_wonde_urn = field(selected, "school_urn"),
      s_wonde_id = ids,
      sfn = field(selected, "forename"),
      sln = field(selected, "surname"),
      dob = substr(field(selected, "date_of_birth.date"), 1L, 10L),
      upn = upn,
      stringsAsFactors = FALSE
    )
    if (all(is.na(students$est_wonde_name))) students$est_wonde_name <- school_name
    if (all(is.na(students$est_wonde_urn))) students$est_wonde_urn <- urn
    
    # Schools flagged as having no usable class descriptions try groups first.
    prefer_group <- identical(metadata_field("class_desc_target_year"),
                              "No class description available")
    sources <- if (prefer_group) c("group", "class") else c("class", "group")
    memberships <- NULL
    used_source <- NA_character_
    for (source in sources) {
      raw <- if (source == "class") x$students_classes else x$students_group
      candidate <- normalise_memberships(raw, ids, source)
      if (!is.null(candidate)) {
        memberships <- candidate
        used_source <- source
        break
      }
    }
    if (is.null(memberships)) {
      record_issue(i, urn, school_name, "No usable class or registration group data")
      # Preserve every pupil so subsequent missing-class checks can find them.
      students$c_wonde_id <- NA_character_
      students$c_wonde_name <- NA_character_
      students$class_name <- NA_character_
      students$t_wonde_ID <- NA_character_
      students$tfn <- NA_character_
      students$tln <- NA_character_
      students$t_full <- NA_character_
      students$t_main <- NA
      return(students)
    }
    if (isTRUE(verbose)) message("Using ", used_source, " memberships for ", school_id)
    missing_ids <- setdiff(ids, unique(memberships$s_wonde_id))
    if (length(missing_ids)) {
      record_issue(i, urn, school_name,
                   paste0(length(missing_ids), " student(s) have no class/group match"))
    }
    # Left join: repeats a pupil for each class/teacher record, keeps unmatched.
    students$.order <- seq_len(nrow(students))
    result <- merge(students, memberships, by = "s_wonde_id", all.x = TRUE,
                    sort = FALSE)
    result <- result[order(result$.order), , drop = FALSE]
    result$.order <- NULL
    rownames(result) <- NULL
    result
  })
  
  parts <- Filter(Negate(is.null), parts)
  if (!length(parts)) return(NULL)
  result <- do.call(rbind, parts)
  rownames(result) <- NULL
  result <- rename_to_configured_names(result)
  attr(result, "issues") <- if (length(issues)) do.call(rbind, issues) else empty_issues
  result
}

