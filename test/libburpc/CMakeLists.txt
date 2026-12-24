message(STATUS "(EC) Generating burpc tests")

set(TESTS_C read1 readburp readfloat)
set(TESTS_CPP1 readcc setit write1 write2 write2f maxlen obs)
set(TESTS_CPP2 val elements)

foreach(test ${TESTS_C})
   add_executable(${test}c EXCLUDE_FROM_ALL ${test}.c)
   target_link_libraries(${test}c burp::burpc rmn::rmn)
   add_test(NAME ${test}c COMMAND ${CMAKE_CURRENT_BINARY_DIR}/${test}c ${brpfile})
   add_dependencies(test_execs ${test}c)
endforeach()

foreach(test ${TESTS_CPP1})
   add_executable(${test}c EXCLUDE_FROM_ALL ${test}.cpp)
   target_link_libraries(${test}c burp::burpc rmn::rmn)
   add_test(NAME ${test} COMMAND ${CMAKE_CURRENT_BINARY_DIR}/${test}c ${brpfile})
   add_dependencies(test_execs ${test}c)
endforeach()

if(TARGET burpc-shared)
    add_test(NAME libburpc-doctests COMMAND ${CMAKE_CURRENT_LIST_DIR}/run-rpnpy-doctests.sh ${CMAKE_BINARY_DIR})
    add_dependencies(test_execs burpc-shared)
else()
    message(WARNING "target burpc-share is not defined, cannot run doctests burpc component of rpnpy")
endif()

# Longer tests
#foreach(test ${TESTS_CPP2})
#   add_executable(${test}c ${test}.cpp)
#   target_link_libraries(${test}c burp::burpc rmn::rmn)
#   add_test(NAME ${test}c COMMAND ${CMAKE_CURRENT_BINARY_DIR}/${test}c -f ${brpfile})
#   add_dependencies(check ${test}c)
#endforeach()
