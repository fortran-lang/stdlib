# Simulate a cross compile so feature checks cannot rely on try_run.
set(CMAKE_SYSTEM_NAME "${CMAKE_HOST_SYSTEM_NAME}")
if(CMAKE_HOST_SYSTEM_PROCESSOR STREQUAL "x86_64")
  set(CMAKE_SYSTEM_PROCESSOR "aarch64")
else()
  set(CMAKE_SYSTEM_PROCESSOR "x86_64")
endif()
