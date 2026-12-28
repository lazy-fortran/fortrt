cmake_minimum_required(VERSION 3.20)
project(fortrt VERSION 0.1.0 LANGUAGES Fortran)

include(GNUInstallDirs)

option(FORTRT_BUILD_TESTS "Build fortrt tests" ${PROJECT_IS_TOP_LEVEL})
option(FORTRT_INSTALL "Install fortrt and its package files" ${PROJECT_IS_TOP_LEVEL})

file(GLOB FORTRT_SOURCES CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/src/*.f90")
# An archive also with BUILD_SHARED_LIBS: fortrt_stop calls put_error_byte, which
# only ffc supplies, and a shared library would need it.
add_library(fortrt STATIC ${FORTRT_SOURCES})
add_library(fortrt::fortrt ALIAS fortrt)
set_target_properties(fortrt PROPERTIES
    Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules"
    POSITION_INDEPENDENT_CODE ON
)
target_include_directories(fortrt PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_BINARY_DIR}/modules>
    $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}/fortrt>
)

if(FORTRT_BUILD_TESTS)
    enable_testing()
    foreach(name IN ITEMS complex edit elementary intrinsics mathematics number strings wide_functions wide_numbers)
        add_executable(fortrt_test_${name} test/test_${name}.f90)
        target_link_libraries(fortrt_test_${name} PRIVATE fortrt)
        add_test(NAME fortrt_${name} COMMAND fortrt_test_${name})
    endforeach()
endif()

if(FORTRT_INSTALL)
    install(TARGETS fortrt EXPORT fortrtConfig
        LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
        ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
        RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
    )
    install(DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/modules/"
        DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/fortrt
        FILES_MATCHING PATTERN "*.mod"
    )
    install(EXPORT fortrtConfig NAMESPACE fortrt::
        DESTINATION ${CMAKE_INSTALL_LIBDIR}/cmake/fortrt
    )
endif()
