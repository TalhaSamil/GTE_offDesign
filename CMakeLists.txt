cmake_minimum_required(VERSION 3.18)
project(gtperf LANGUAGES Fortran)

set(CMAKE_POSITION_INDEPENDENT_CODE ON)

# Pick user funcv if present, otherwise stub
set(USER_FUNCV "${CMAKE_CURRENT_SOURCE_DIR}/generated/funcv_user.f90")
set(STUB_FUNCV "${CMAKE_CURRENT_SOURCE_DIR}/src/gtperf_funcv_stub.f90")

if (EXISTS "${USER_FUNCV}")
  message(STATUS "Including user funcv: ${USER_FUNCV}")
  set(FUNCV_SRC "${USER_FUNCV}")
else()
  message(STATUS "No user funcv found (Phase 4). Using stub: ${STUB_FUNCV}")
  set(FUNCV_SRC "${STUB_FUNCV}")
endif()

set(GTPERF_SRC
  src/gtperf_orig_interfaces.f90
  src/gtperf_c_bindings.f90
  src/gtperf_funcv_dispatch.f90
  ${FUNCV_SRC}                       # <— ensure this is here
  src/bleedExtractionDesignFunction.f
  src/combustorDesignFunction.f
  src/combustorOffDesignFunction.f
  src/compressorDesignFunction.f
  src/compressorOffDesignFunction.f
  src/conDiNozzleOffDesign.f
  src/cooledTurbineDesignFunction.f
  src/cooledTurbineOffDesignFunction.f
  src/gasFunctions.f
  src/gasTables.f
  src/mathFiles.f
  src/mixerDesignFunction.f
  src/Nozzle_CD_design.f
  src/read_map_file.f
)

add_library(gtperf SHARED ${GTPERF_SRC})
set_target_properties(gtperf PROPERTIES
  OUTPUT_NAME gtperf
  Fortran_MODULE_DIRECTORY "${CMAKE_BINARY_DIR}/mod"
)
target_sources(gtperf PRIVATE src/gtperf_intrinsics.f90)

