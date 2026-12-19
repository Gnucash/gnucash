add_subdirectory(core)

set(shell_SOURCES
    book-business.cpp
    book-commands.cpp
    book-dates.cpp
    book-listing.cpp
    book-shell.cpp)

set(shell_HEADERS book.hpp)

add_library(gnc-shell STATIC ${shell_SOURCES} ${shell_HEADERS})
target_include_directories(gnc-shell PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_definitions(gnc-shell PRIVATE -DG_LOG_DOMAIN=\"gnc.shell\")
target_link_libraries(gnc-shell
    PUBLIC gnc-shell-core
    PRIVATE gnc-app-utils gnc-engine gnc-core-utils PkgConfig::GLIB2)

add_subdirectory(test)

set_local_dist(shell_DIST_local CMakeLists.txt ${shell_SOURCES} ${shell_HEADERS})
set(shell_DIST ${shell_DIST_local} ${shell_core_DIST} ${test_shell_DIST} PARENT_SCOPE)
