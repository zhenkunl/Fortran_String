add_library(test_runner STATIC "${CMAKE_CURRENT_SOURCE_DIR}/test_runner.F90")
target_link_libraries(test_runner PUBLIC ${PROJECT_NAME})

set(
  test_names
  test_constructors
  test_operators
  test_methods
  test_predicates_numeric
  test_io_ansi
)

foreach(test_name IN LISTS test_names)
  add_executable(${test_name} "${CMAKE_CURRENT_SOURCE_DIR}/${test_name}.F90")
  target_link_libraries(${test_name} PRIVATE test_runner ${PROJECT_NAME})
  add_test(NAME ${test_name} COMMAND ${test_name})
endforeach()
