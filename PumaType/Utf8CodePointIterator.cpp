#include "pch.h"
#include "Utf8CodePointIterator.hpp"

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

		const std::size_t avail = static_cast<std::size_t>(end - p);
		const uint8_t b0 = p[0];

		if ((b0 & 0x80u) == 0u) {
			return { Character(p), 1 };
		}

		if ((b0 & 0xE0u) == 0xC0u && avail >= 2) {
			const uint8_t b1 = p[1];
			if ((b1 & 0xC0u) == 0x80u) {
				const char32_t cp = ((b0 & 0x1Fu) << 6) | (b1 & 0x3Fu);
				if (cp >= 0x80) {
					return { Character(p), 2 };
				}
			}
		}

		if ((b0 & 0xF0u) == 0xE0u && avail >= 3) {
			const uint8_t b1 = p[1];
			const uint8_t b2 = p[2];
			if ((b1 & 0xC0u) == 0x80u && (b2 & 0xC0u) == 0x80u) {
				const char32_t cp = ((b0 & 0x0Fu) << 12)
					| ((b1 & 0x3Fu) << 6)
					| (b2 & 0x3Fu);
				if (cp >= 0x800 && !(cp >= 0xD800 && cp <= 0xDFFF)) {
					return { Character(p), 3 };
				}
			}
		}

		if ((b0 & 0xF8u) == 0xF0u && avail >= 4) {
			const uint8_t b1 = p[1];
			const uint8_t b2 = p[2];
			const uint8_t b3 = p[3];
			if ((b1 & 0xC0u) == 0x80u && (b2 & 0xC0u) == 0x80u && (b3 & 0xC0u) == 0x80u) {
				const char32_t cp = ((b0 & 0x07u) << 18)
					| ((b1 & 0x3Fu) << 12)
					| ((b2 & 0x3Fu) << 6)
					| (b3 & 0x3Fu);
				if (cp >= 0x10000 && cp <= 0x10FFFF) {
					return { Character(p), 4 };
				}
			}
		}

		return { Character(replacementCharacter), 1 };
	}
}
