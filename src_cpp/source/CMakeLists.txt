#****************************************************
# Nerlnet Source NIF (libsource_nif.so)
#
#  - fast CSV -> NerlTensor batch parsing for CSV sources
#  - live sensor streaming (camera, tcp/udp/http NRLS frames, plugins,
#    synthetic test signals) for "sensor" / "camDummy" sources
#
# Targets:
#   sourceNIF               OBJECT library, linked into the libsource_nif.so module
#   nerl_sensor_example     example sensor plugin (sdk/nerlnet_sensor.h)
#   source_core_tests       native unit tests (ctest -R source_core)
# *****************************************************/

project(sourceNIF)

set(SRC_CODE
    "SourceCore.h"
    "SourceCore.cpp"
    "Source.h"
    "Source.cpp"
    "SourceNIF.h"
    "SourceNIF.cpp"
    "sdk/nerlnet_sensor.h"
    "drivers/SensorDriver.h"
    "drivers/DriverUtils.h"
    "drivers/DriverFactory.cpp"
    "drivers/CsvDriver.cpp"
    "drivers/SyntheticDriver.cpp"
    "drivers/NetworkDrivers.cpp"
    "drivers/PluginDriver.cpp"
    "drivers/CameraDriver.cpp"
)

add_library(${PROJECT_NAME} OBJECT ${SRC_CODE})
target_include_directories(${PROJECT_NAME} PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(${PROJECT_NAME} PUBLIC nerltensorCodec nerl_nif_base)

# Optional OpenCV camera driver (NERL_OPENCV = AUTO | ON | OFF)
if(NOT NERL_OPENCV STREQUAL "OFF")
    if(NERL_OPENCV STREQUAL "ON")
        find_package(OpenCV REQUIRED COMPONENTS core imgproc videoio)
    else()
        find_package(OpenCV QUIET COMPONENTS core imgproc videoio)
    endif()
    if(OpenCV_FOUND)
        message(STATUS "[NERLNET] Source NIF camera driver enabled (OpenCV ${OpenCV_VERSION})")
        target_compile_definitions(${PROJECT_NAME} PRIVATE NERL_HAS_OPENCV=1)
        target_link_libraries(${PROJECT_NAME} PUBLIC ${OpenCV_LIBS})
        target_include_directories(${PROJECT_NAME} PRIVATE ${OpenCV_INCLUDE_DIRS})
    else()
        message(STATUS "[NERLNET] OpenCV not found - camera driver disabled (stream cameras with src_py/nerlSensors)")
    endif()
endif()

# Example plugin: also exercised by the Erlang source NIF tests.
add_library(nerl_sensor_example MODULE "examples/example_sensor_plugin.c")
target_include_directories(nerl_sensor_example PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}/sdk")
set_target_properties(nerl_sensor_example PROPERTIES
    PREFIX "lib" SUFFIX ".so"
    C_VISIBILITY_PRESET hidden
    LIBRARY_OUTPUT_DIRECTORY "${CMAKE_BINARY_DIR}")
target_link_libraries(nerl_sensor_example PRIVATE m)

# Native unit tests (no Erlang VM needed).
add_executable(source_core_tests EXCLUDE_FROM_ALL
    "tests/source_core_tests.cpp"
    "SourceCore.cpp" "Source.cpp"
    "drivers/DriverFactory.cpp" "drivers/CsvDriver.cpp" "drivers/SyntheticDriver.cpp"
    "drivers/NetworkDrivers.cpp" "drivers/PluginDriver.cpp" "drivers/CameraDriver.cpp")
target_include_directories(source_core_tests PRIVATE "${CMAKE_CURRENT_SOURCE_DIR}")
target_link_libraries(source_core_tests PRIVATE nerltensorCodec Threads::Threads ${CMAKE_DL_LIBS})
target_compile_definitions(source_core_tests PRIVATE
    NERL_SENSOR_EXAMPLE_PLUGIN="$<TARGET_FILE:nerl_sensor_example>")
add_dependencies(source_core_tests nerl_sensor_example)
