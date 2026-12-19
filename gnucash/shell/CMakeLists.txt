set(shell_SOURCES
    business.scm
    dates.scm
    grammar.scm
    main.scm
    narrative.scm
    query.scm)

gnc_add_scheme_targets(scm-shell
    SOURCES "${shell_SOURCES}"
    OUTPUT_DIR "gnucash/shell"
    DEPENDS "scm-app-utils;scm-core-utils;scm-engine"
    MAKE_LINKS)

add_subdirectory(test)

set_local_dist(shell_DIST_local CMakeLists.txt ${shell_SOURCES})
set(shell_DIST ${shell_DIST_local} ${test_shell_DIST} PARENT_SCOPE)
