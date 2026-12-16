cmake_minimum_required(VERSION 3.13)

project(git-belt VERSION 0.1.0 LANGUAGES C)

if(WIN32)
  message(FATAL_ERROR "git-belt supports POSIX systems only (macOS, Linux, BSD); Windows is not supported yet.")
endif()

# Install to ~/.local unless a prefix is given (-DCMAKE_INSTALL_PREFIX=... or
# cmake --install build --prefix ...).
if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT AND DEFINED ENV{HOME})
  set(CMAKE_INSTALL_PREFIX "$ENV{HOME}/.local" CACHE PATH "Install prefix" FORCE)
endif()

include(GNUInstallDirs)

set(CMAKE_C_STANDARD 99)
set(CMAKE_C_STANDARD_REQUIRED ON)
set(CMAKE_C_EXTENSIONS OFF)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  set(CMAKE_BUILD_TYPE Release CACHE STRING "Build type" FORCE)
endif()

add_executable(git-belt
  src/main.c
  src/diag.c
  src/git.c
  src/parse.c
  src/plan.c
  src/prompt.c
  src/state.c
  src/util.c)
target_compile_definitions(git-belt PRIVATE
  _POSIX_C_SOURCE=200809L
  GIT_BELT_VERSION="${PROJECT_VERSION}")
if(CMAKE_C_COMPILER_ID MATCHES "GNU|Clang")
  target_compile_options(git-belt PRIVATE -Wall -Wextra -Wpedantic)
endif()

install(TARGETS git-belt RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
install(FILES man/git-belt.1 DESTINATION ${CMAKE_INSTALL_MANDIR}/man1)

include(CTest)
if(BUILD_TESTING)
  add_executable(pty-run tests/pty-run.c)
  target_compile_definitions(pty-run PRIVATE _XOPEN_SOURCE=600)
  set(GIT_BELT_TESTS
    usage
    comments
    errors
    dry_run_stack
    symref_alias
    remote_warning
    run_stack
    decline
    needs_terminal
    up_to_date
    conflict_continue
    state_guards
    option_C)
  foreach(t IN LISTS GIT_BELT_TESTS)
    add_test(NAME ${t}
      COMMAND sh ${CMAKE_CURRENT_SOURCE_DIR}/tests/run-tests.sh
              $<TARGET_FILE:git-belt> $<TARGET_FILE:pty-run>
              ${CMAKE_CURRENT_BINARY_DIR}/test-tmp/${t} ${t})
  endforeach()
endif()
