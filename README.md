Projects for defining the Puma standard libraries.

The current release version is recorded in `VERSION.txt`.

## Building the libraries

CMake 3.21 or newer provides x64 presets for all supported platforms. Use the
matching host toolchain: Visual Studio on Windows, Clang and Make on Linux,
or the Xcode command-line tools and Make on macOS. Linux requires the C++
standard-library development headers. Configure, build, and
test with the preset for your target and configuration, for example:

```sh
cmake --preset linux-x64-debug
cmake --build --preset linux-x64-debug
ctest --preset linux-x64-debug
cmake --install out/build/linux-x64-debug --prefix "$HOME/Puma"
```

The available presets are `win-x64-debug`, `win-x64-release`,
`linux-x64-debug`, `linux-x64-release`, `osx-x64-debug`, and
`osx-x64-release`. Windows presets use the CMake-selected Visual Studio
generator and build configuration; Linux and macOS builds use Clang and Make.
The existing Visual Studio solution continues to build the Windows libraries.
The install step places static libraries in `lib/<runtime>/<Debug|Release>`
and public headers in `include` beneath the chosen prefix. Link PumaConsole or
PumaFile before PumaType; the consumer must use a compatible C++ ABI and
standard library. All three platform builds and tests run on native GitHub
Actions runners.

`PumaType::StringIterator` iterates over UTF-8 code points in a `PumaType::String`.
It validates complete sequences and replaces each maximal subpart
of an ill-formed sequence with U+FFFD, following Unicode's recommended
substitution practice. Iteration resumes immediately after the maximal subpart
and does not modify the underlying bytes. `String::Length()` counts the
resulting elements, including replacements.
