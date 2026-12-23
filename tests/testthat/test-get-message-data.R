test_that("Packages with src code & C syntax errors fail gracefully", {
  expect_error(
    get_message_data(test_package("r_src_err_1")),
    "Parsing error: found an odd number (3)", fixed = TRUE
  )
  # TODO(#209): reactivate these. See discussion in #199 -- for now, the simplest
  #   way forward is to accept some misbehavior on erroneous C files that won't parse,
  #   and leave it to users to get their C files compiling first before running
  #   get_message_data().
  # expect_error(
  #   get_message_data(test_package("r_src_err_2")),
  #   "Parsing error: unmatched parentheses", fixed = TRUE
  # )
  # expect_error(
  #   get_message_data(test_package("r_src_err_3")),
  #   "Parsing error: unmatched parentheses", fixed = TRUE
  # )
})

test_that("Partially named messaging arguments are an error", {
  expect_error(
    get_message_data(test_package("plural_semi_named")),
    "found a call to ngettext that names only some of its messaging arguments",
    fixed = TRUE
  )
})

test_that("Custom translation functions work in R and src", {
  message_data = get_message_data(
    test_package("custom_translation"),
    custom_translation_functions = list(
      R = c('MyTranslator:fmt|1', 'MyDotsTranslator:...\\excluded'),
      src = 'MySrcTranslator:1'
    )
  )
  expect_identical(
    message_data$msgid,
    c(
      "A default message", "you found me!", "a translated", "argument",
      "A default message", "a standard src message", "An untranslated string"
    )
  )

  message_data = get_message_data(
    test_package("custom_translation"),
    custom_translation_functions = list(
      R = c('MyOtherTranslator:target_arg|2', 'MyPluralTranslator:singular|3,plural|4'),
      src = 'MyArg4Translator:4'
    )
  )
  expect_identical(
    message_data$msgid,
    c(
      "A default message", "A default message", "you found me too!", "found by position",
      NA_character_, NA_character_, "a standard src message", "Another untranslated string"
    )
  )
  expect_identical(
    message_data$msgid_plural,
    list(NULL, NULL, NULL, NULL, c("singular", "plural"), c("another singular", "another plural"), NULL, NULL)
  )
})

test_that("custom_translation_functions$src handles defaults, duplicates, and overrides (#318)", {
  # Redundant specification of a default src function should match default behavior
  expect_identical(
    get_message_data(
      test_package("r_src_untranslated"),
      custom_translation_functions = list(src = "error:1")
    ),
    get_message_data(test_package("r_src_untranslated"))
  )

  expect_identical(
    get_message_data(
      test_package("r_src_c"),
      custom_translation_functions = list(src = "ngettext:0")
    ),
    get_message_data(test_package("r_src_c"))
  )

  # Exact duplicate specifications in custom_translation_functions$src are deduplicated
  expect_identical(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(src = c("MySrcTranslator:1", "MySrcTranslator:1"))
    ),
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(src = "MySrcTranslator:1")
    )
  )

  # Redundant snprintf:3 and custom override of a default src function work as expected
  pkg = withr::local_tempdir()
  dir.create(file.path(pkg, "src"))
  writeLines(c("Package: customSrc", "Version: 0.1.0"), file.path(pkg, "DESCRIPTION"))
  writeLines(
    c(
      'void f(char *buf) {',
      '  snprintf(buf, 10, "formatted %d");',
      '  error(1, "custom error arg");',
      '}'
    ),
    file.path(pkg, "src", "test.c")
  )
  message_data = get_message_data(
    pkg,
    custom_translation_functions = list(src = c("snprintf:3", "error:2"))
  )
  expect_identical(message_data$msgid, c("formatted %d", "custom error arg"))
})

test_that("faulty custom_translation_functions specs error", {
  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(src = "abc:def")
    ),
    "All inputs for src must be key-value pairs like fn:arg1", fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(src = "abc:1:2")
    ),
    "All inputs for src must be key-value pairs like fn:arg1", fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(src = c("MySrcTranslator:1", "MySrcTranslator:2"))
    ),
    "Conflicting custom translator specification(s) for src: MySrcTranslator", fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("r_src_c"),
      custom_translation_functions = list(src = "ngettext:1")
    ),
    "Invalid custom translator specification for src: ngettext must use ngettext:0.",
    fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(R = "abc")
    ),
    "All inputs for R must be key-value pairs like fn:arg1|n1[,arg2|n2] or fn:...\\arg1,...,argn.",
    fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(R = "abc:def:ghi")
    ),
    "All inputs for R must be key-value pairs like fn:arg1|n1[,arg2|n2] or fn:...\\arg1,...,argn.",
    fixed = TRUE
  )

  expect_error(
    get_message_data(
      test_package("custom_translation"),
      custom_translation_functions = list(R = "abc:def")
    ),
    "All inputs for R must be key-value pairs like fn:arg1|n1[,arg2|n2] or fn:...\\arg1,...,argn.",
    fixed = TRUE
  )
})

test_that("Message exclusions are respected", {
  expect_all_match(
    get_message_data(test_package("r_msg"))$msgid,
    c("skip me for translation", "me too", "me three"),
    fixed = TRUE, invert = TRUE
  )

  # C-level exclusions
  expect_all_match(
    get_message_data(test_package("r_src_c"))$msgid,
    c("Watch me disappear", "Like a ghost", "Into thin air"),
    fixed = TRUE, invert = TRUE
  )

  # mismatch of start/end counts in a file
  expect_error(
    get_message_data(test_package("r_err_1")),
    "Invalid # notranslate start/end.*start\\(s\\)"
  )
  # end comes before start, so there's a mismatch even if the counts are the same
  expect_error(
    get_message_data(test_package("r_err_2")),
    "Invalid # notranslate start/end.*Unmatched"
  )
})

test_that("Pre-processor macros don't break parentheses matching", {
  # solution is hacky, but this test at least helps prevent regression going forward
  expect_identical(get_message_data(test_package("unusual_msg"))[file == 'z.c']$msgid, "You found me!")
})
