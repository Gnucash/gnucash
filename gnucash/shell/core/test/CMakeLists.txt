set(test_shell_core_SOURCES gtest-shell-core.cpp)
set(test_shell_core_INCLUDES ${CMAKE_CURRENT_SOURCE_DIR}/..)
set(test_shell_core_LIBS gnc-shell-core gtest gtest_main)

gnc_add_test(test-shell-core "${test_shell_core_SOURCES}"
    test_shell_core_INCLUDES test_shell_core_LIBS)

set_dist_list(test_shell_core_DIST CMakeLists.txt ${test_shell_core_SOURCES})
