cmake_minimum_required(VERSION 3.20)
project(fortimas VERSION 0.1.0 LANGUAGES Fortran C)

option(FORTIMAS_BUILD_TESTING "Build the tests" ${PROJECT_IS_TOP_LEVEL})
set(FORTIMAS_FORTIO_SOURCE_DIR "" CACHE PATH "fortio checkout to use instead of fetching it")
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
set(CMAKE_Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules")

include(FetchContent)
if(FORTIMAS_FORTIO_SOURCE_DIR)
    FetchContent_Declare(fortio SOURCE_DIR "${FORTIMAS_FORTIO_SOURCE_DIR}")
else()
    FetchContent_Declare(fortio
        GIT_REPOSITORY https://github.com/lazy-fortran/fortio.git
        GIT_TAG main)
endif()
FetchContent_MakeAvailable(fortio)

set(FORTIMAS_SOURCES
    src/fortimas_map.f90
    src/fortimas_dd.f90
    src/fortimas_ids.f90
    src/fortimas_netcdf.f90
    src/fortimas_convert.f90
    src/fortimas_alh5.f90
    src/fortimas_c.f90)

# One shared library with the C API for C, Python (ctypes) and other FFIs,
# fortio linked in.
add_library(fortimas SHARED ${FORTIMAS_SOURCES})
target_link_libraries(fortimas PRIVATE fortio)
target_include_directories(fortimas PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/include>
    $<INSTALL_INTERFACE:include>)

include(GNUInstallDirs)
install(TARGETS fortimas LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR})
install(FILES include/fortimas.h DESTINATION ${CMAKE_INSTALL_INCLUDEDIR})

if(FORTIMAS_BUILD_TESTING)
    enable_testing()
    # Tests run in the source tree: they read test/fixtures and write below build/.
    file(MAKE_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}/build")
    set(test_env "FORTIMAS_DD_DIR=$ENV{FORTIMAS_DD_DIR}")
    foreach(name dd ids dd_release netcdf)
        add_executable(test_${name} test/test_${name}.f90)
        target_link_libraries(test_${name} PRIVATE fortimas fortio)
        add_test(NAME ${name} COMMAND test_${name} WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}")
        set_tests_properties(${name} PROPERTIES ENVIRONMENT "${test_env}" SKIP_RETURN_CODE 77)
    endforeach()
    add_executable(test_capi test/c/test_capi.c)
    target_link_libraries(test_capi PRIVATE fortimas)
    add_test(NAME capi COMMAND test_capi WORKING_DIRECTORY "${CMAKE_CURRENT_SOURCE_DIR}")
    set_tests_properties(capi PROPERTIES ENVIRONMENT "${test_env}" SKIP_RETURN_CODE 77)
    find_package(Python3 COMPONENTS Interpreter)
    if(Python3_FOUND)
        add_test(NAME python COMMAND Python3::Interpreter
            "${CMAKE_CURRENT_SOURCE_DIR}/python/tests/test_fortimas.py")
        set_tests_properties(python PROPERTIES ENVIRONMENT
            "${test_env};FORTIMAS_LIBRARY=$<TARGET_FILE:fortimas>;PYTHONPATH=${CMAKE_CURRENT_SOURCE_DIR}/python"
            SKIP_RETURN_CODE 77)
        # IMAS-Python as an oracle, from the interpreter in FORTIMAS_IMAS_PYTHON
        add_test(NAME imas_interop COMMAND Python3::Interpreter
            "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/imas_interop.py"
            "${CMAKE_CURRENT_SOURCE_DIR}/build/imas-interop")
        set_tests_properties(imas_interop PROPERTIES ENVIRONMENT
            "${test_env};FORTIMAS_IMAS_PYTHON=$ENV{FORTIMAS_IMAS_PYTHON};FORTIMAS_LIBRARY=$<TARGET_FILE:fortimas>;PYTHONPATH=${CMAKE_CURRENT_SOURCE_DIR}/python"
            SKIP_RETURN_CODE 77 LABELS slow)
        add_test(NAME imas_al COMMAND Python3::Interpreter
            "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/imas_al.py"
            "${CMAKE_CURRENT_SOURCE_DIR}/build/imas-al")
        set_tests_properties(imas_al PROPERTIES ENVIRONMENT
            "${test_env};FORTIMAS_IMAS_PYTHON=$ENV{FORTIMAS_IMAS_PYTHON};FORTIMAS_LIBRARY=$<TARGET_FILE:fortimas>;PYTHONPATH=${CMAKE_CURRENT_SOURCE_DIR}/python"
            SKIP_RETURN_CODE 77 LABELS slow)
        add_test(NAME imas_convert COMMAND Python3::Interpreter
            "${CMAKE_CURRENT_SOURCE_DIR}/test/fixtures/imas_convert.py")
        set_tests_properties(imas_convert PROPERTIES ENVIRONMENT
            "${test_env};FORTIMAS_IMAS_PYTHON=$ENV{FORTIMAS_IMAS_PYTHON};FORTIMAS_LIBRARY=$<TARGET_FILE:fortimas>;PYTHONPATH=${CMAKE_CURRENT_SOURCE_DIR}/python"
            SKIP_RETURN_CODE 77 LABELS slow)
    endif()
endif()
