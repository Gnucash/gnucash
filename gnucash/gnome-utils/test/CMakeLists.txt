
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


add_executable(test-ui-loop test-ui-loop.c)
target_link_libraries(test-ui-loop PRIVATE gnc-gnome-utils PkgConfig::GTK3)
add_dependencies(testbuild test-ui-loop)
add_test(NAME ui-loop COMMAND test-ui-loop)
set_tests_properties(ui-loop PROPERTIES TIMEOUT 15)

add_executable(test-option-widget test-option-widget.cpp)
target_link_libraries(test-option-widget PRIVATE gnc-gnome-utils gnc-engine PkgConfig::GTK3)
add_dependencies(testbuild test-option-widget)
add_test(NAME option-widget COMMAND test-option-widget)
set_tests_properties(option-widget PROPERTIES SKIP_RETURN_CODE 77)

set_dist_list(test_gnome_utils_DIST CMakeLists.txt test-ui-loop.c test-option-widget.cpp test-load-gnome-utils-module.scm)
