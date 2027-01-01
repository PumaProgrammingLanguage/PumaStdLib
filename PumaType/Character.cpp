// PumaType.Character : Defines a character type for the Puma programming language.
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
#include "framework.h"
#include "Character.hpp"
#include "String.hpp" // needed for Character::ToString()
#include <cstddef>
#include <cstring>

namespace PumaType
{
	namespace
	{
		constexpr uint8_t UTF8CharSizeLookup[32] =
		{
			1, 1, 1, 1, 1, 1, 1, 1,
			1, 1, 1, 1, 1, 1, 1, 1,
			1, 1, 1, 1, 1, 1, 1, 1,
			2, 2, 2, 2,
			3, 3,
			4,
			1
		};
	}

	Character::Character() noexcept
		: packedCharacter(0U)
	{
	}

	Character::Character(const Character& source) noexcept
		: packedCharacter(source.packedCharacter)
	{
	}

	Character::Character(const uint8_t* data) noexcept
	: packedCharacter(0U)
	{
		if (data == nullptr)
		{
			return;
		}

		const uint8_t charSize = Size(data[0]); // 1..4

		// Copy up to 4 bytes from the input data into the codeUnits array.
		std::memcpy(codeUnits, data, charSize);
	}

	Character::~Character() noexcept = default;

	Character& Character::operator=(const Character& source) noexcept
	{
		if (this != &source)
		{
			packedCharacter = source.packedCharacter;
		}
		return *this;
	}

	String Character::ToString() const noexcept
	{
		const uint8_t charSize = Size(codeUnits[0]); // 1..4
		return String(codeUnits, charSize);
	}

	// Returns a pointer to the UTF-8 bytes of the string.
	// Do not delete the returned pointer; it is managed by the String class.
	// The returned pointer is valid as long as the String object is alive and not modified.
	// Return string that is not NUL-terminated; use Size() to determine the length in bytes.
	const uint8_t* Character::ToUTF8() const noexcept
	{
		return codeUnits;
	}

	const uint8_t Character::Size() const noexcept
	{
		return UTF8CharSizeLookup[codeUnits[0] >> 3];
	}

	const uint8_t Character::Size(const uint8_t c) noexcept
	{
		return UTF8CharSizeLookup[c >> 3];
	}
} // namespace PumaType