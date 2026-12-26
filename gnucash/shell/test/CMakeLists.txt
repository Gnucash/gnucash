set(test_shell_book_SOURCES gtest-shell-book.cpp)
set(test_shell_book_INCLUDES
    ${CMAKE_CURRENT_SOURCE_DIR}/..
    ${CMAKE_BINARY_DIR}/common
    ${CMAKE_SOURCE_DIR}/common)
set(test_shell_book_LIBS gnc-shell gnc-app-utils gnc-engine gnc-core-utils PkgConfig::GLIB2 gtest)

gnc_add_test(test-shell-book "${test_shell_book_SOURCES}"
    test_shell_book_INCLUDES test_shell_book_LIBS)

find_package(Python3 QUIET COMPONENTS Interpreter)
if(Python3_Interpreter_FOUND AND UNIX)
    get_guile_env()
    set(shell_tests)
    foreach(script test-shell test-business test-native test-shell-readline)
        set(shell_editing "")
        if(script STREQUAL test-shell-readline AND READLINE_LIBRARY AND READLINE_INCLUDE_DIR)
            set(shell_editing --readline)
        endif()
        # prefixed, as test names such as test-business are already taken
        add_test(NAME cli-${script} COMMAND ${Python3_EXECUTABLE}
            ${CMAKE_CURRENT_SOURCE_DIR}/${script}.py $<TARGET_FILE:gnucash-cli> ${shell_editing})
        list(APPEND shell_tests cli-${script})
    endforeach()
    set_tests_properties(${shell_tests} PROPERTIES
        ENVIRONMENT "GNC_UNINSTALLED=YES;GNC_BUILDDIR=${CMAKE_BINARY_DIR};${GUILE_ENV};GSETTINGS_BACKEND=memory")
endif()

set_dist_list(test_shell_DIST
    CMakeLists.txt
    ${test_shell_book_SOURCES}
    test-shell.py
    test-shell-readline.py
    test-business.py
    test-native.py)
