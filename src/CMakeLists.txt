set(dir "${CMAKE_CURRENT_SOURCE_DIR}")

set(
  srcs
  "${dir}/string_type.F90"
  "${dir}/submodules/string_helpers.F90"
  "${dir}/submodules/string_constructors.F90"
  "${dir}/submodules/string_operators.F90"
  "${dir}/submodules/string_methods.F90"
  "${dir}/submodules/string_predicates.F90"
  "${dir}/submodules/string_numeric.F90"
  "${dir}/submodules/string_ansi.F90"
  "${dir}/submodules/string_io.F90"
  "${dir}/string.F90"
)

set(
  MODULE_OUTPUT_DIR
  "${CMAKE_CURRENT_BINARY_DIR}/include"
)

add_library(
  "${PROJECT_NAME}-lib"
  ${srcs}
)

set_target_properties(
  "${PROJECT_NAME}-lib"
  PROPERTIES
  POSITION_INDEPENDENT_CODE TRUE
  OUTPUT_NAME "${PROJECT_NAME}"
  VERSION "${PROJECT_VERSION}"
  SOVERSION "${PROJECT_VERSION_MAJOR}"
  Fortran_MODULE_DIRECTORY "${MODULE_OUTPUT_DIR}"
)

if(FORTRAN_STRING_HAS_REAL128)
  target_compile_definitions(
    "${PROJECT_NAME}-lib"
    PUBLIC
    FORTRAN_STRING_HAS_REAL128
  )
endif()

target_include_directories(
  "${PROJECT_NAME}-lib"
  INTERFACE
  $<BUILD_INTERFACE:${MODULE_OUTPUT_DIR}>
  $<INSTALL_INTERFACE:${CMAKE_INSTALL_INCLUDEDIR}>
)

if(INSTALL_PROJECT)
  install(
    TARGETS
    "${PROJECT_NAME}-lib"
    EXPORT
    "${PROJECT_NAME}-targets"
    LIBRARY DESTINATION "${CMAKE_INSTALL_LIBDIR}"
    ARCHIVE DESTINATION "${CMAKE_INSTALL_LIBDIR}"
  )
  install(
    FILES
    "${MODULE_OUTPUT_DIR}/string.mod"
    "${MODULE_OUTPUT_DIR}/string_type.mod"
    DESTINATION "${CMAKE_INSTALL_INCLUDEDIR}"
  )
endif()
