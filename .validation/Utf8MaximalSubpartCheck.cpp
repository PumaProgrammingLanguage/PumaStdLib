#include "String.hpp"

#include <cassert>
#include <cstdint>
#include <initializer_list>
#include <string_view>

using namespace PumaType;
using namespace std::literals;

static void check(std::string_view input, std::initializer_list<std::string_view> expected)
{
	String string(input.data(), input.size());
	auto stringIt = string.begin();
	for (const auto value : expected) {
		assert(stringIt != string.end());
		const Character stringChar = *stringIt;
		assert(std::string_view(reinterpret_cast<const char*>(stringChar.ToUTF8()), stringChar.Size()) == value);
		++stringIt;
	}
	assert(stringIt == string.end());
	assert(string.Length() == expected.size());
	assert(string.Size() == input.size());
	assert(std::string_view(reinterpret_cast<const char*>(string.ToUTF8()), string.Size()) == input);
}

int main()
{
	constexpr auto r = "\xEF\xBF\xBD"sv;
	check(""sv, {});
	check("A\0Z"sv, { "A"sv, "\0"sv, "Z"sv });
	check("\xC2\x80\xDF\xBF\xE0\xA0\x80\xED\x9F\xBF\xEE\x80\x80\xEF\xBF\xBF\xF0\x90\x80\x80\xF4\x8F\xBF\xBF"sv,
		{ "\xC2\x80"sv, "\xDF\xBF"sv, "\xE0\xA0\x80"sv, "\xED\x9F\xBF"sv, "\xEE\x80\x80"sv, "\xEF\xBF\xBF"sv, "\xF0\x90\x80\x80"sv, "\xF4\x8F\xBF\xBF"sv });
	check("\xC2" "A"sv, { r, "A"sv });
	check("\xE2\x82" "A"sv, { r, "A"sv });
	check("\xF0\x9F\x98" "A"sv, { r, "A"sv });
	check("\xF0\x9F" "A"sv, { r, "A"sv });
	check("\xC2\xC2\xA2"sv, { r, "\xC2\xA2"sv });
	check("\xE2\x82"sv, { r });
	check("\xF0\x9F\x98"sv, { r });
	check("\xE0\xA0\xC2\xA2"sv, { r, "\xC2\xA2"sv });
	check("\xF4\x8F\x80\xC2\xA2"sv, { r, "\xC2\xA2"sv });
	check("\xE0\xA0\x80\x80"sv, { "\xE0\xA0\x80"sv, r });
	check("\x80\xBF\xC0\xAF\xC1\xBF\xF5\x80\x80\x80\xFF"sv, { r,r,r,r,r,r,r,r,r,r,r });
	check("\xE0\x9F\x80"sv, { r,r,r });
	check("\xED\xA0\x80"sv, { r,r,r });
	check("\xF0\x8F\xBF\xBF"sv, { r,r,r,r });
	check("\xF4\x90\x80\x80"sv, { r,r,r,r });
	check("\xC2\0Z"sv, { r, "\0"sv, "Z"sv });
	check("0123456789ABCDE\xC2Z"sv, { "0"sv, "1"sv, "2"sv, "3"sv, "4"sv, "5"sv, "6"sv, "7"sv, "8"sv, "9"sv, "A"sv, "B"sv, "C"sv, "D"sv, "E"sv, r, "Z"sv });

	const String empty;
	assert(empty.begin() == empty.end());
	StringIterator defaultIt;
	assert(defaultIt == StringIterator{});
	++defaultIt;
	assert(defaultIt == StringIterator{});

	for (unsigned int b = 0x80; b <= 0xFF; ++b) {
		const char input[] = { static_cast<char>(static_cast<unsigned char>(b)), 'A' };
		check(std::string_view(input, 2), { r, "A"sv });
	}
}
