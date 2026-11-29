project(common)

set(ANGELSCRIPT_DIR ${CMAKE_HOME_DIRECTORY}/../third-party/angelscript/sdk/angelscript)

include_directories(${ANGELSCRIPT_DIR}/include)
link_directories(${ANGELSCRIPT_DIR}/lib)

include_directories(${ZLIB_INCLUDE_DIR} ${CURL_INCLUDE_DIR})

file(GLOB GAME_HEADERS
    "../server/game/*.h"
    "../server/game/ai/*.h"
    "../server/game/ai/awareness/*.h"
    "../server/game/ai/combat/*.h"
    "../server/game/ai/movement/*.h"
    "../server/game/ai/navigation/*.h"
    "../server/game/ai/planning/*.h"
    "../server/game/ai/teamplay/*.h"
    "../server/game/ascript/*.h"
    "../server/game/ascript/addon/*.h")

file(GLOB GAME_SOURCES
    "../server/game/*.cpp"
    "../server/game/ai/*.cpp"
    "../server/game/ai/awareness/*.cpp"
    "../server/game/ai/combat/*.cpp"
    "../server/game/ai/movement/*.cpp"
    "../server/game/ai/navigation/*.cpp"
    "../server/game/ai/planning/*.cpp"
    "../server/game/ai/teamplay/*.cpp"
    "../server/game/ascript/*.cpp"
    "../server/game/ascript/addon/*.cpp")

file(GLOB EXECOMMON_SOURCES
     "facilities/*.cpp"
     "helpers/*.cpp"
     "types/*.cpp"
     "../server/sv_web.cpp"
     "../server/sv_main.cpp")

file(GLOB EXECOMMON_HEADERS
     "*.h")

if (${CMAKE_SYSTEM_NAME} MATCHES "Windows")
    file(GLOB EXECOMMON_PLATFORM_SOURCES "platform/win32/*.cpp")
    file(GLOB EXECOMMON_PLATFORM_HEADERS "platform/win32/*.h")
endif()

if (UNIX AND NOT APPLE)
    file(GLOB EXECOMMON_PLATFORM_SOURCES
         "platform/linux/*.cpp"
         "platform/unix/*.cpp")
    file(GLOB EXECOMMON_PLATFORM_HEADERS
         "platform/linux/*.h"
         "platform/unix/*.h")
endif()

if (MSVC)
    set_source_files_properties("facilities/cm_trace_avx.cpp" PROPERTIES COMPILE_FLAGS "/arch:AVX")
else()
    set_source_files_properties("facilities/cm_trace_sse42.cpp" PROPERTIES COMPILE_FLAGS "-msse4.2")
    set_source_files_properties("facilities/cm_trace_avx.cpp" PROPERTIES COMPILE_FLAGS "-mavx")
endif()

add_library(execommon
    ${EXECOMMON_SOURCES}
    ${EXECOMMON_HEADERS}
    ${EXECOMMON_PLATFORM_SOURCES}
    ${EXECOMMON_PLATFORM_HEADERS}
    ${GAME_SOURCES}
    ${GAME_HEADERS})
target_link_libraries(execommon PRIVATE angelscript ${CURL_LIBRARY} ${ZLIB_LIBRARY})
qf_set_output_dir(execommon "")

add_executable(pmove_trace
    tools/pmove_trace.cpp
    facilities/gs_pmove.cpp
    facilities/gs_slidebox.cpp
    helpers/exceptions.cpp
    helpers/q_math.cpp
    types/podvector.cpp)
if (MSVC)
    target_compile_options(pmove_trace PRIVATE /Gy)
    set_property(TARGET pmove_trace APPEND_STRING PROPERTY LINK_FLAGS " /OPT:REF")
elseif (APPLE)
    target_compile_options(pmove_trace PRIVATE -ffunction-sections -fdata-sections)
    set_property(TARGET pmove_trace APPEND_STRING PROPERTY LINK_FLAGS " -Wl,-dead_strip")
else()
    target_compile_options(pmove_trace PRIVATE -ffunction-sections -fdata-sections)
    set_property(TARGET pmove_trace APPEND_STRING PROPERTY LINK_FLAGS " -Wl,--gc-sections")
    target_link_libraries(pmove_trace PRIVATE m)
endif()
qf_set_output_dir(pmove_trace "")

# Replays Rust-port movement recordings through gs_pmove.cpp on a real BSP (see
# rust/docs/movement-and-collision.md). Unlike pmove_trace it links the actual collision model.
add_executable(pmove_replay
    tools/pmove_replay.cpp
    facilities/gs_pmove.cpp
    facilities/gs_slidebox.cpp
    facilities/cm_main.cpp
    facilities/cm_q3bsp.cpp
    facilities/cm_sample.cpp
    facilities/cm_trace.cpp
    facilities/cm_trace_avx.cpp
    facilities/cm_trace_sse42.cpp
    facilities/bsp.cpp
    helpers/exceptions.cpp
    helpers/q_math.cpp
    helpers/q_libc.cpp
    helpers/md5.cpp
    helpers/parsecompat.cpp
    helpers/patch.cpp
    helpers/glob.cpp
    helpers/textstreamwriter.cpp
    types/podvector.cpp
    types/stringview.cpp)
if (MSVC)
    target_compile_options(pmove_replay PRIVATE /Gy)
    set_property(TARGET pmove_replay APPEND_STRING PROPERTY LINK_FLAGS " /OPT:REF")
elseif (APPLE)
    target_compile_options(pmove_replay PRIVATE -ffunction-sections -fdata-sections)
    set_property(TARGET pmove_replay APPEND_STRING PROPERTY LINK_FLAGS " -Wl,-dead_strip")
else()
    target_compile_options(pmove_replay PRIVATE -ffunction-sections -fdata-sections)
    set_property(TARGET pmove_replay APPEND_STRING PROPERTY LINK_FLAGS " -Wl,--gc-sections")
    target_link_libraries(pmove_replay PRIVATE m)
endif()
qf_set_output_dir(pmove_replay "")
