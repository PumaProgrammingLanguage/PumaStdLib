#include "PumaConsole/Console.hpp"
#include "PumaFile/Directory.hpp"
#include "PumaFile/Text.hpp"
#include "PumaType/Character.hpp"
#include "PumaType/String.hpp"

#include <cstring>
#include <filesystem>
#include <iostream>
#include <string>
#include <system_error>
#include <version>

#if defined(PUMA_EXPECT_ARM64) && !defined(_M_ARM64) && !defined(__aarch64__) && !defined(__arm64__)
#error Expected an ARM64 target
#elif defined(PUMA_EXPECT_X64) && !defined(_M_X64) && !defined(__x86_64__)
#error Expected an x64 target
#endif

namespace
{
	bool matches(const PumaType::String& value, const std::string& expected)
	{
		return value.Size() == expected.size() &&
			std::memcmp(value.ToUTF8(), expected.data(), expected.size()) == 0;
	}

	struct TemporaryDirectory
	{
		std::filesystem::path path;
		~TemporaryDirectory()
		{
			std::error_code error;
			std::filesystem::remove(path / "text.txt", error);
			std::filesystem::remove(path, error);
		}
	};
}

int main()
{
	PumaType::String shortString("1234567", 7);
	shortString += shortString;
	if (!matches(shortString, "12345671234567"))
	{
		std::cerr << "Short string self-append failed\n";
		return 1;
	}
	PumaType::String longString("123456789012345", 15);
	longString += shortString;
	if (!matches(longString, "12345678901234512345671234567"))
	{
		std::cerr << "Long string append failed\n";
		return 1;
	}

	const uint8_t bytes[] = { 0xC3, 0xA9 };
	PumaType::Character character(bytes);
	if (!matches(character.ToString(), std::string("\xC3\xA9", 2)))
	{
		std::cerr << "Character copy failed\n";
		return 1;
	}

	const auto directory = std::filesystem::temp_directory_path() / "puma-stdlib-portable-build-check";
	std::error_code error;
	if (!std::filesystem::create_directory(directory, error))
	{
		std::cerr << "Could not create test directory: " << error.message() << '\n';
		return 1;
	}
	TemporaryDirectory cleanup{ directory };
	const std::string filePath = (directory / "text.txt").generic_string();
	PumaType::String path(filePath.data(), filePath.size());
	PumaType::String message("portable text", 13);
	PumaFile::Text file;
	if (!file.Open(path, PumaFile::Text::OpenMode::WRITE_NEW) || !file.WriteLn(message))
	{
		std::cerr << "Could not write test file\n";
		return 1;
	}
	file.Close();
	if (!file.Open(path, PumaFile::Text::OpenMode::READ) || !matches(file.ReadLn(), "portable text"))
	{
		std::cerr << "Could not read test file\n";
		return 1;
	}
	file.Close();
	if (PumaFile::Directory::GetCurrentDirectory().Size() == 0)
	{
		std::cerr << "Could not read current directory\n";
		return 1;
	}
	PumaConsole::Write("");
	return 0;
}
