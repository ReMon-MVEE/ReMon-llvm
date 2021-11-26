set(CHECKPOINT_SOURCES
  libcheckpoint.cpp)

set(x86_64_SOURCES
  ${CHECKPOINT_SOURCES})

set(i386_SOURCES
  ${CHECKPOINT_SOURCES})

set(i686_SOURCES
  ${i386_SOURCES})

include_directories(..)

set(CHECKPOINT_CFLAGS ${SANITIZER_COMMON_CFLAGS})

add_compiler_rt_component(checkpoint)

foreach(arch ${CHECKPOINT_SUPPORTED_ARCH})
  if(CAN_TARGET_${arch})
    add_compiler_rt_runtime(clang_rt.checkpoint
     STATIC
     ARCHS ${arch}
     SOURCES ${${arch}_SOURCES}
     CFLAGS ${CHECKPOINT_CFLAGS}
     PARENT_TARGET checkpoint)
  endif()
endforeach()
