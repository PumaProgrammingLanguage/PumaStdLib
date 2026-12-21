// PumaType.Utf8CodePointIterator : Defines a UTF-8 code point iterator for the Puma programming language.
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
			cur_ += decode_at(cur_, end_).size;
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
