// PumaType.StringIterator : Defines a UTF-8 code point iterator for the Puma programming language.
//
// Puma standard library for the Puma programming language
//   as defined in the document "The Puma Programming Language Specification"
//   available at https://github.com/ThePumaProgrammingLanguage
//
// Copyright © 2024-2026 by Darryl Anthony Burchfield
//
//   Licensed under the Apache License, Version 2.0 (the "License") WITH LLVM-exception;
//   you may not use this file except in compliance with the License.
//   You may obtain a copy of the License at
//       http://www.apache.org/licenses/LICENSE-2.0
//
//   Unless required by applicable law or agreed to in writing, software
//   distributed under the License is distributed on an "AS IS" BASIS,
//   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
//   See the License for the specific language governing permissions and
//   limitations under the License.
#include "pch.h"
#include "StringIterator.hpp"

namespace PumaType
{
	namespace
	{
		const uint8_t replacementCharacter[] = { 0xEFu, 0xBFu, 0xBDu };

		struct Utf8DecodeResult
		{
			std::size_t consumed;
			bool valid;
		};

		Utf8DecodeResult decodeUtf8(const uint8_t* cur, const uint8_t* end) noexcept
		{
			if (cur == end) return { 0, false };
			const auto first = static_cast<unsigned char>(cur[0]);
			if (first < 0x80) return { 1, true };
			std::size_t size = 0;
			if (first >= 0xC2 && first <= 0xDF) size = 2;
			else if (first >= 0xE0 && first <= 0xEF) size = 3;
			else if (first >= 0xF0 && first <= 0xF4) size = 4;
			else return { 1, false };
			const std::size_t available = static_cast<std::size_t>(end - cur);
			if (available == 1) return { 1, false };
			const auto second = static_cast<unsigned char>(cur[1]);
			if (second < 0x80 || second > 0xBF ||
				(first == 0xE0 && second < 0xA0) ||
				(first == 0xED && second > 0x9F) ||
				(first == 0xF0 && second < 0x90) ||
				(first == 0xF4 && second > 0x8F)) return { 1, false };
			for (std::size_t i = 2; i < size; ++i) {
				if (i == available) return { i, false };
				const auto byte = static_cast<unsigned char>(cur[i]);
				if (byte < 0x80 || byte > 0xBF) return { i, false };
			}
			return { size, true };
		}
	}

	StringIterator::StringIterator(const uint8_t* cur, const uint8_t* end) noexcept
		: cur_(cur), end_(end)
	{
	}

	Character StringIterator::operator*() const noexcept
	{
		if (cur_ == nullptr || cur_ >= end_) {
			return Character(replacementCharacter);
		}

		return decode_at(cur_, end_).character;
	}

	StringIterator& StringIterator::operator++() noexcept
	{
		if (cur_ != nullptr && cur_ < end_) {
			cur_ += decode_at(cur_, end_).size;
		}
		return *this;
	}

	StringIterator StringIterator::operator++(int) noexcept
	{
		StringIterator tmp = *this;
		++(*this);
		return tmp;
	}

	bool StringIterator::operator==(const StringIterator& other) const noexcept
	{
		return cur_ == other.cur_;
	}

	bool StringIterator::operator!=(const StringIterator& other) const noexcept
	{
		return !(*this == other);
	}

	StringIterator::Decoded StringIterator::decode_at(const uint8_t* p, const uint8_t* end) noexcept
	{
		if (p == nullptr || p >= end) {
			return { Character(replacementCharacter), 0 };
		}

		const auto decoded = decodeUtf8(p, end);
		return { Character(decoded.valid ? p : replacementCharacter),
			static_cast<std::ptrdiff_t>(decoded.consumed) };
	}
}
