#include "Utf8Char.hpp"

#include <cassert>
#include <compare>
#include <concepts>
#include <iterator>
#include <sstream>
#include <string>
#include <string_view>

using namespace PumaType;
using namespace std::literals;

static_assert(std::forward_iterator<Utf8CharIterator>);
static_assert(Utf8CharView{}.empty());
static_assert(Utf8CharView{}.length() == 0);
static_assert(Utf8CharView{ "a\xC2\xA2\xE2\x82\xAC\xF0\x9F\x98\x80"sv }.length() == 4);
static_assert(Utf8CharView{ "\xE2\x82"sv }.length() == 2);
static_assert((*Utf8CharView{ "\xE2\x82"sv }.begin()).size() == 1);
static_assert(Utf8Char{ { 'a' } } == "a"sv);

int main()
{
	Utf8CharIterator defaultIterator;
	assert(defaultIterator == Utf8CharIterator{});
	++defaultIterator;
	assert(defaultIterator == Utf8CharIterator{});
	assert(Utf8CharView{}.begin() == Utf8CharView{}.end());

	for (unsigned int b = 0; b < 256; ++b) {
		Utf8Char ch{ { static_cast<char>(static_cast<unsigned char>(b)) } };
		const std::size_t expected = b < 0xC0 || b >= 0xF8 ? 1
			: b < 0xE0 ? 2 : b < 0xF0 ? 3 : 4;
		assert(ch.size() == expected);
		assert(ch.length() == (b == 0 ? 0u : 1u));
		assert(ch.view().size() == expected);
	}

	constexpr std::string_view input = "A\xC2\xA2\xE2\x82\xAC\xF0\x9F\x98\x80\0Z"sv;
	Utf8CharView view{ input };
	assert(view.size() == input.size());
	assert(view.length() == 6);
	auto it = view.begin();
	assert(*it++ == "A"sv);
	assert(*it++ == "\xC2\xA2"sv);
	assert(*it++ == "\xE2\x82\xAC"sv);
	assert(*it++ == "\xF0\x9F\x98\x80"sv);
	const Utf8Char nul = *it++;
	assert(nul.length() == 0 && nul.size() == 1 && nul.view() == "\0"sv);
	assert(*it++ == "Z"sv);
	assert(it == view.end());
	++it;
	assert(it == view.end());

	const Utf8Char a{ { 'a' } };
	const Utf8Char b{ { 'b' } };
	assert(a == a && a != b && a < b && a < "b"sv && "b"sv > a);
	std::ostringstream stream;
	stream << a << nul;
	assert(stream.str() == "a\0"s);

	for (const std::string_view malformed : { "\xC2"sv, "\xE2\x82"sv,
		"\xF0\x9F\x98"sv, "\x80\xFF"sv }) {
		const Utf8CharView malformedView{ malformed };
		assert(malformedView.length() == malformed.size());
		std::string output;
		for (const Utf8Char ch : malformedView) {
			assert(ch.size() == 1);
			output.append(ch.data(), ch.size());
		}
		assert(output == malformed);
	}

	const Utf8CharView unvalidated{ "\xC2X"sv };
	assert(unvalidated.length() == 1);
	assert(*unvalidated.begin() == "\xC2X"sv);
}
