#include "pch.h"
#include "Utf8CodePointIterator.hpp"
#include "Utf8Char.hpp"

namespace PumaType
{
	namespace
	{
		const uint8_t replacementCharacter[] = { 0xEFu, 0xBFu, 0xBDu };
	}

	Utf8CodePointIterator::Utf8CodePointIterator(const uint8_t* cur, const uint8_t* end) noexcept
		: cur_(cur), end_(end)
	{
	}

	Character Utf8CodePointIterator::operator*() const noexcept
	{
		if (cur_ == nullptr || cur_ >= end_) {
			return Character(replacementCharacter);
		}

		return decode_at(cur_, end_).character;
	}

	Utf8CodePointIterator& Utf8CodePointIterator::operator++() noexcept
	{
		if (cur_ != nullptr && cur_ < end_) {
			cur_ += decode_at(cur_, end_).bytes;
		}
		return *this;
	}

	Utf8CodePointIterator Utf8CodePointIterator::operator++(int) noexcept
	{
		Utf8CodePointIterator tmp = *this;
		++(*this);
		return tmp;
	}

	bool Utf8CodePointIterator::operator==(const Utf8CodePointIterator& other) const noexcept
	{
		return cur_ == other.cur_;
	}

	bool Utf8CodePointIterator::operator!=(const Utf8CodePointIterator& other) const noexcept
	{
		return !(*this == other);
	}

	Utf8CodePointIterator::Decoded Utf8CodePointIterator::decode_at(const uint8_t* p, const uint8_t* end) noexcept
	{
		if (p == nullptr || p >= end) {
			return { Character(replacementCharacter), 0 };
		}

		const auto decoded = detail::decodeUtf8(p, end);
		return { Character(decoded.valid ? p : replacementCharacter),
			static_cast<std::ptrdiff_t>(decoded.consumed) };
	}
}
