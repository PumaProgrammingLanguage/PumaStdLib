cmake_minimum_required(VERSION 3.21)
project(PumaStdLib VERSION 0.3.0 LANGUAGES CXX)

if(APPLE AND CMAKE_OSX_ARCHITECTURES)
	set(PUMA_TARGET_PROCESSOR "${CMAKE_OSX_ARCHITECTURES}")
elseif(WIN32 AND CMAKE_CXX_COMPILER_ARCHITECTURE_ID)
	set(PUMA_TARGET_PROCESSOR "${CMAKE_CXX_COMPILER_ARCHITECTURE_ID}")
else()
	set(PUMA_TARGET_PROCESSOR "${CMAKE_SYSTEM_PROCESSOR}")
endif()
string(TOLOWER "${PUMA_TARGET_PROCESSOR}" PUMA_TARGET_PROCESSOR)

if(PUMA_TARGET_PROCESSOR MATCHES "^(x86_64|amd64|x64)$" AND CMAKE_SIZEOF_VOID_P EQUAL 8)
	set(PUMA_TARGET_ARCH x64)
elseif(PUMA_TARGET_PROCESSOR MATCHES "^(arm64|aarch64)$" AND CMAKE_SIZEOF_VOID_P EQUAL 8)
	set(PUMA_TARGET_ARCH arm64)
else()
	message(FATAL_ERROR "Unsupported target architecture: ${PUMA_TARGET_PROCESSOR}")
endif()

if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
	set(PUMA_RUNTIME_ID linux-${PUMA_TARGET_ARCH})
elseif(APPLE)
	set(PUMA_RUNTIME_ID osx-${PUMA_TARGET_ARCH})
elseif(WIN32)
	set(PUMA_RUNTIME_ID win-${PUMA_TARGET_ARCH})
else()
	message(FATAL_ERROR "Unsupported target system: ${CMAKE_SYSTEM_NAME}")
endif()
if(DEFINED PUMA_EXPECTED_RUNTIME_ID AND NOT PUMA_RUNTIME_ID STREQUAL PUMA_EXPECTED_RUNTIME_ID)
	message(FATAL_ERROR "Expected ${PUMA_EXPECTED_RUNTIME_ID}, but the toolchain targets ${PUMA_RUNTIME_ID}")
endif()

add_library(PumaType STATIC
	PumaType/Character.cpp
	PumaType/Object.cpp
	PumaType/String.cpp
	PumaType/StringIterator.cpp
	PumaType/Value.cpp)
add_library(PumaFile STATIC PumaFile/Directory.cpp PumaFile/Text.cpp)
add_library(PumaConsole STATIC PumaConsole/Console.cpp)

foreach(target IN ITEMS PumaType PumaFile PumaConsole)
	target_compile_features(${target} PUBLIC cxx_std_20)
	target_include_directories(${target} PUBLIC
		$<BUILD_INTERFACE:${PROJECT_SOURCE_DIR}>
		$<INSTALL_INTERFACE:include>)
endforeach()
target_link_libraries(PumaFile PUBLIC PumaType)
target_link_libraries(PumaConsole PUBLIC PumaType)

install(TARGETS PumaType PumaFile PumaConsole
	ARCHIVE DESTINATION "lib/${PUMA_RUNTIME_ID}/$<CONFIG>")
install(FILES PumaType/Character.hpp PumaType/Object.hpp PumaType/String.hpp
	PumaType/StringIterator.hpp PumaType/Value.hpp DESTINATION include/PumaType)
install(FILES PumaFile/Directory.hpp PumaFile/Text.hpp DESTINATION include/PumaFile)
install(FILES PumaConsole/Console.hpp DESTINATION include/PumaConsole)

include(CTest)
if(BUILD_TESTING)
	add_executable(PumaPortableBuildCheck tests/PortableBuildCheck.cpp)
	target_link_libraries(PumaPortableBuildCheck PRIVATE PumaConsole PumaFile)
	if(PUMA_TARGET_ARCH STREQUAL "arm64")
		target_compile_definitions(PumaPortableBuildCheck PRIVATE PUMA_EXPECT_ARM64)
	else()
		target_compile_definitions(PumaPortableBuildCheck PRIVATE PUMA_EXPECT_X64)
	endif()
	add_test(NAME PortableBuildCheck COMMAND PumaPortableBuildCheck)

	add_executable(PumaUtf8MaximalSubpartCheck .validation/Utf8MaximalSubpartCheck.cpp)
	target_include_directories(PumaUtf8MaximalSubpartCheck PRIVATE PumaType)
	target_link_libraries(PumaUtf8MaximalSubpartCheck PRIVATE PumaType)
	if(MSVC)
		target_compile_options(PumaUtf8MaximalSubpartCheck PRIVATE /UNDEBUG)
	else()
		target_compile_options(PumaUtf8MaximalSubpartCheck PRIVATE -UNDEBUG)
	endif()
	add_test(NAME Utf8MaximalSubpartCheck COMMAND PumaUtf8MaximalSubpartCheck)
endif()
