cmake_minimum_required(VERSION 3.21)
project(PumaStdLib VERSION 0.3.0 LANGUAGES CXX)

if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
	set(PUMA_RUNTIME_ID linux-x64)
elseif(APPLE AND (CMAKE_OSX_ARCHITECTURES STREQUAL "x86_64" OR
		(NOT CMAKE_OSX_ARCHITECTURES AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")))
	set(PUMA_RUNTIME_ID osx-x64)
elseif(WIN32 AND CMAKE_SIZEOF_VOID_P EQUAL 8 AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$")
	set(PUMA_RUNTIME_ID win-x64)
else()
	message(FATAL_ERROR "Unsupported target: ${CMAKE_SYSTEM_NAME} ${CMAKE_SYSTEM_PROCESSOR} ${CMAKE_OSX_ARCHITECTURES}")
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
