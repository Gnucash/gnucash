
set(GNOME_UTILS_GUI_TEST_INCLUDE_DIRS
  ${CMAKE_BINARY_DIR}/common
  ${CMAKE_SOURCE_DIR}/gnucash/gnome-utils
  ${CMAKE_SOURCE_DIR}/libgnucash/engine
  ${GUILE_INCLUDE_DIRS}
)
set(GNOME_UTILS_GUI_TEST_LIBS
  test-core
  gnc-gnome-utils
)

set(GUILE_DEPENDS
  scm-gnome-utils
  test-core
  gnc-test-engine
  gnc-app-utils
  gnc-core-utils
  gnc-engine
)

gnc_add_scheme_test_targets(scm-test-load-gnome-utils-module
    SOURCES "test-load-gnome-utils-module.scm"
    OUTPUT_DIR "tests"
    DEPENDS "${GUILE_DEPENDS}")

gnc_add_scheme_tests(test-load-gnome-utils-module.scm)


set(object_references_test_INCLUDES
  ${GNOME_UTILS_GUI_TEST_INCLUDE_DIRS}
  ${CMAKE_SOURCE_DIR}/common/test-core
)
set(object_references_test_LIBS gnc-gnome-utils gnc-engine gtest)
set_dist_list(test_gnome_utils_DIST CMakeLists.txt test-load-gnome-utils-module.scm
  gtest-object-references-dialog.cpp)

gnc_add_test(test-object-references-dialog gtest-object-references-dialog.cpp
  object_references_test_INCLUDES object_references_test_LIBS)

# GTK caches the class template for the life of the process. Run each
# fallback test in a fresh process, without a GoogleTest death test.
get_property(object_references_test_env TEST test-object-references-dialog PROPERTY ENVIRONMENT)
set_property(TEST test-object-references-dialog APPEND PROPERTY ENVIRONMENT
  "GTEST_FILTER=-Template/ObjectReferencesTemplateTest.*")
foreach(case RANGE 0 1)
  add_test(NAME test-object-references-template-${case}
    COMMAND test-object-references-dialog
    --gtest_filter=Template/ObjectReferencesTemplateTest.ShowsDefaultMessage/${case})
  set_property(TEST test-object-references-template-${case} PROPERTY ENVIRONMENT
    "${object_references_test_env}")
endforeach()
