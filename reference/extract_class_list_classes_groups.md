# Extract class lists using classes or registration groups

Creates a class list for selected year codes from Wonde student data.
Uses \`students_classes\` or, when necessary, registration groups in
\`students_group\`. Returns the configured WondeCL column names.

## Usage

``` r
extract_class_list_classes_groups(
  WondeData,
  schools,
  yearCodes,
  verbose = TRUE,
  schools_id_column = "id"
)
```

## Arguments

- WondeData:

  A named list of school-level Wonde extracts.

- schools:

  School metadata containing the key specified by \`schools_id_column\`,
  and preferably \`URN\`, \`name\`, \`class_desc_target_year\`, and
  \`target_year_registration_groups\`.

- yearCodes:

  Character vector of student year codes to include (matched exactly).

- verbose:

  Show progress messages.

- schools_id_column:

  Name of the school identifier column in \`schools\` matching the names
  of \`WondeData\`. Defaults to \`"id"\`.

## Value

A data frame with configured student, establishment, class and teacher
fields, or NULL if no student data is available. The \`issues\`
attribute contains a data frame with \`Index\`, \`URN\`, \`SchoolName\`,
and \`Issue\` columns.

## See also

\[extract_class_list()\]

Other class_list:
[`add_student_to_school_class()`](https://Jake-Powell.github.io/WondeCL/reference/add_student_to_school_class.md),
[`clean_teacher_names()`](https://Jake-Powell.github.io/WondeCL/reference/clean_teacher_names.md),
[`create_school_blanks()`](https://Jake-Powell.github.io/WondeCL/reference/create_school_blanks.md),
[`produce_class_lists()`](https://Jake-Powell.github.io/WondeCL/reference/produce_class_lists.md),
[`reduce_to_best_teacher()`](https://Jake-Powell.github.io/WondeCL/reference/reduce_to_best_teacher.md),
[`remove_class()`](https://Jake-Powell.github.io/WondeCL/reference/remove_class.md),
[`remove_school_from_class_list()`](https://Jake-Powell.github.io/WondeCL/reference/remove_school_from_class_list.md),
[`remove_student_from_class()`](https://Jake-Powell.github.io/WondeCL/reference/remove_student_from_class.md),
[`update_class_name()`](https://Jake-Powell.github.io/WondeCL/reference/update_class_name.md),
[`update_class_teacher()`](https://Jake-Powell.github.io/WondeCL/reference/update_class_teacher.md),
[`update_school_name()`](https://Jake-Powell.github.io/WondeCL/reference/update_school_name.md),
[`update_student_class()`](https://Jake-Powell.github.io/WondeCL/reference/update_student_class.md)
