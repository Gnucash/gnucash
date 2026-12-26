# The generic shell. It must not depend on any GnuCash module.
set(shell_core_SOURCES
    commands.cpp
    session.cpp
    text.cpp)

set(shell_core_HEADERS shell-core.hpp)

add_library(gnc-shell-core STATIC ${shell_core_SOURCES} ${shell_core_HEADERS})
target_include_directories(gnc-shell-core PUBLIC ${CMAKE_CURRENT_SOURCE_DIR})

find_library(READLINE_LIBRARY readline)
find_path(READLINE_INCLUDE_DIR readline/readline.h)
if (READLINE_LIBRARY AND READLINE_INCLUDE_DIR)
    target_compile_definitions(gnc-shell-core PRIVATE GNC_SHELL_READLINE)
    target_include_directories(gnc-shell-core PRIVATE ${READLINE_INCLUDE_DIR})
    target_link_libraries(gnc-shell-core PRIVATE ${READLINE_LIBRARY})
endif()

add_subdirectory(test)

set_local_dist(shell_core_DIST_local CMakeLists.txt ${shell_core_SOURCES} ${shell_core_HEADERS})
set(shell_core_DIST ${shell_core_DIST_local} ${test_shell_core_DIST} PARENT_SCOPE)
