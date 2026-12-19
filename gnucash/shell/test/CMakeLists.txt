set(shell_test_SOURCES
    test-shell-dates.scm
    test-shell-grammar.scm)

if (HAVE_SRFI64)
    gnc_add_scheme_test_targets(scm-test-shell
        SOURCES "${shell_test_SOURCES}"
        OUTPUT_DIR "tests"
        DEPENDS "scm-shell;scm-srfi64-extras")
    gnc_add_scheme_tests("${shell_test_SOURCES}")
endif()

set_dist_list(test_shell_DIST
    CMakeLists.txt
    ${shell_test_SOURCES}
    test-shell.py
    test-shell-readline.py
    test-business.py)
