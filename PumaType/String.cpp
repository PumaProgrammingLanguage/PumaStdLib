// PumaType.String : Defines a string type for the Puma programming language.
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
#include "String.hpp"
#include <memory.h>
#include <new>

namespace PumaType
{

	// Default-constructs an empty String (no heap allocation).
	String::String() noexcept
	{
		// Initialize the union to represent an empty string (short string with length 0).
		packedStringUnion = {};
	}

	// Constructs a String from cstr and explicit length in bytes.
	String::String(const char* data, size_t dataSize) noexcept
		: String(reinterpret_cast<const uint8_t*>(data), dataSize)
	{
	}

	// Constructs a String from raw UTF‑8 bytes and explicit length in bytes.
	String::String(const uint8_t* data, size_t dataSize) noexcept
		: String()
	{
		if (data == nullptr || dataSize == 0)
		{
			// Empty string: no heap allocation needed, just leave the default empty state.
			return;
		}
		// Check if the string can be stored as a short string (fits within the codeUnits array).
		if (dataSize <= sizeof(shortStr.codeUnits))
		{
			// Short string: store directly in the union (no heap allocation).
			// Long flag and owner flags are already 0. 
			
			// Length is stored in the lower 4 bits of the tag.
			shortStr.tag = static_cast<uint8_t>(dataSize & LENGTH_MASK);
			if (dataSize > 0)
			{
				// Copy the string data into the codeUnits array.
				memcpy_s(shortStr.codeUnits, sizeof(shortStr.codeUnits), data, dataSize);
			}
		}
		else
		{
			uint8_t* buf = new (nothrow) uint8_t[dataSize];
			if (buf != nullptr)
			{
				// Copy the string data into the newly allocated buffer.
				memcpy_s(buf, dataSize, data, dataSize);
				longStr.ptr = buf;
				// Set as long string with ownership.
				longStr.tag = LONG_OWNER_FLAG;
				// Store the string size in bytes.
				longStr.strSize = static_cast<uint32_t>(dataSize);
			}
			// else failed to allocate string
			//     already initialized to empty string, so no need to do anything.
		}
	}

	// Constructs a String by copying or moving the ownership from another String.
	String::String(String& source, bool moveOwner) noexcept
		: String()
	{
		// Copy the source string's data into this string.
		packedStringUnion = source.packedStringUnion;

		// check if we should transfer ownership
		if(moveOwner && source.isLongOwner())
		{
			// transfer ownership of the string data from the source to this string.
			// Set the source string as a borrower (non-owner) since ownership is being transferred.
			source.SetBorrower();
			// Set this string as the new owner of the data.
			SetOwner();
		}
		else
		{
			SetBorrower();
		}
	}

	// Constructs a String from a PumaType::Character.
	String::String(const PumaType::Character& ch) noexcept
		: String()
	{
		packedStringUnion = ch.ToString().packedStringUnion;
		// Note: Character::ToString() returns a String, which will be a short string. Zero to four bytes.
	}

	// Destructor - releases the resources held by the String object.
	String::~String() noexcept
	{
		release();
	}

	// Copy assignment operator - copies the content of another String into this String.
	String& String::operator=(const String& source) noexcept
	{
		if (this == &source)
		{
			return *this;
		}

		// Release current resources before copying new data.
		release();
		// Copy the source string's data into this string.
		packedStringUnion = source.packedStringUnion;
		// String assignments doesn't transfer ownership.
		if (isLongOwner())
		{
			SetBorrower();
		}
		return *this;
	}

	// Append a string to this string (concatenation). Returns a new String with the combined content.
	String& String::operator+=(const String& other) noexcept
	{
		// Implementation of operator+=
		size_t stringSize = Size() + other.Size();

		// Check if the string can be stored as a short string (fits within the codeUnits array).
		if (stringSize <= sizeof(shortStr.codeUnits))
		{
			// Short string: store directly in the union (no heap allocation).
			// Long flag and owner flags are already 0. 

			if (stringSize > 0)
			{
				// append the other string data into the codeUnits array starting at one beyond the current size.
				memcpy_s(shortStr.codeUnits + Size(), sizeof(shortStr.codeUnits) - Size(), other.shortStr.codeUnits, other.Size());
			}
			else
			{
				// If the resulting string is empty, just set the tag to 0 which sets the length to 0.
				shortStr.tag = 0;
			}
			// Update the length after copying so Size() still gives the original append offset.
			shortStr.tag = static_cast<uint8_t>(stringSize & LENGTH_MASK);
		}
		else // long string: allocate a new buffer for the concatenated result.
		{
			if (isLongOwner())
			{
				// If this string is a long owner, we can reallocate the existing buffer to accommodate the new size.
				uint8_t* newBuf = new (nothrow) uint8_t[stringSize];
				if (newBuf != nullptr)
				{
					// Copy the existing string data into the new buffer.
					memcpy_s(newBuf, stringSize, longStr.ptr, Size());
					// Append the other string data into the new buffer.
					memcpy_s(newBuf + Size(), stringSize - Size(), other.ToUTF8(), other.Size());
					// Free the old buffer.
					delete[] longStr.ptr;
					// Update the pointer and size.
					longStr.ptr = newBuf;
					longStr.strSize = static_cast<uint32_t>(stringSize);
				}
				// else allocation failed: keep the original string.
			}
			else
			{
				// If this string is not a long owner, we need to allocate a new buffer for the concatenated result.
				uint8_t* buf = new (nothrow) uint8_t[stringSize];
				if (buf != nullptr)
				{
					// Copy the existing string data into the new buffer.
					memcpy_s(buf, stringSize, ToUTF8(), Size());
					// Append the other string data into the new buffer.
					memcpy_s(buf + Size(), stringSize - Size(), other.ToUTF8(), other.Size());
					longStr.ptr = buf;
					longStr.tag = LONG_OWNER_FLAG;
					longStr.strSize = static_cast<uint32_t>(stringSize);
				}
				// else allocation failed: keep the original string.
			}
		}
		
		return *this;
	}

	// Concatenation operator - returns a new String that is the concatenation of two strings.
	String String::operator+(const String& other) const noexcept
	{
		String temp(ToUTF8(), Size()); // Create an independent copy of the current string
		temp += other; // Use operator+= to append the other string
		return String(temp, true); // Transfer ownership before the temporary is destroyed
	}

	// Returns true if this String is a short string (fits within the codeUnits array).
	bool String::isShort() const noexcept
	{
		// A short string is identified by the LONG_FLAG bit not set (SHORT_FLAG) in the tag.
		return (shortStr.tag & SHORT_MASK) == SHORT_FLAG;
	}

	// Returns true if this String is a long string (only applicable for long strings; short strings are value types and do not have an owner flag).
	bool String::isLong() const noexcept
	{
		// A long string is identified by the LONG_FLAG bit set in the tag.
		return (longStr.tag & LONG_MASK) == LONG_FLAG;
	}

	// Returns true if this String is a long owner (only applicable for long strings; short strings are value types and do not have an owner flag).
	bool String::isLongOwner() const noexcept
	{
		// A long string is an owner if both the LONG_FLAG and OWNER_FLAG bits are set in the tag.
		return (longStr.tag & LONG_OWNER_MASK) == LONG_OWNER_FLAG;
	}

	// Sets this String as an owner of its data (only applicable for long strings; short strings are value types and do not have an owner flag).
	void String::SetOwner() noexcept
	{
		// Only applicable for long strings; short strings are value types (stored directly in the union).
		if (isLong())
		{
			// Set the owner flag for long strings.
			longStr.tag |= OWNER_FLAG;
		}
		// Short strings are value types and do not have an owner flag, so we do nothing for short strings.
	}

	// Sets this String as a borrower of its data (only applicable for long strings; short strings are value types and do not have an owner flag).
	void String::SetBorrower() noexcept
	{
		// Only applicable for long strings; short strings are value types (stored directly in the union).
		if (isLong())
		{
			// Clear the owner flag for long strings.
			longStr.tag &= ~OWNER_FLAG;
		}
		// Short strings are value types and do not have an owner flag, so we do nothing for short strings.
	}

	// Returns true if this String is an owner of its data (only applicable for long strings; short strings are value types and do not have an owner flag).
	bool String::IsOwner() const noexcept
	{
		// Only applicable for long strings; short strings are value types (stored directly in the union).
		return isLongOwner();
	}

	// Returns the length of the string in characters (code points).
	uint32_t String::Length() const noexcept
	{
		uint32_t charCount = 0;
		for (auto it = begin(); it != end(); ++it)
		{
			// Increment the character count for each code point in the string.
			++charCount;
		}
		return charCount;
	}

	// Returns the size of the string in bytes.
	size_t String::Size() const noexcept
	{
		return isShort()
			? static_cast<size_t>(shortStr.tag & LENGTH_MASK)
			: static_cast<size_t>(longStr.strSize);
	}

	// Returns an iterator to the first code point in the string for iteration.
	Utf8CodePointIterator String::begin() const noexcept
	{
		const uint8_t* data = ToUTF8();
		return Utf8CodePointIterator(data, data + Size());
	}

	// Returns an iterator to one past the last code point in the string for iteration.
	Utf8CodePointIterator String::end() const noexcept
	{
		const uint8_t* end = ToUTF8() + Size();
		return Utf8CodePointIterator(end, end);
	}

	// Returns the size of the String object itself in bytes (not the string data).
	size_t String::SizeVar() const noexcept
	{
		return sizeof(String);
	}

	// Returns a pointer to the UTF-8 bytes of the string.
	// Do not delete the returned pointer; it is managed by the String class.
	// The returned pointer is valid as long as the String object is alive and not modified.
	// Return string that is not NUL-terminated; use Size() to determine the length in bytes.
	const uint8_t* String::ToUTF8() const noexcept
	{
		return isShort() ? shortStr.codeUnits : longStr.ptr;
	}

	// Releases the resources held by the String object, if it is a long owner.
	void String::release() noexcept
	{
		if (isLongOwner() && longStr.ptr != nullptr)
		{
			delete[] longStr.ptr;
		}

		packedStringUnion = {};
	}

	// Returns a new String that is a copy of this String.
	String String::ToString() noexcept
	{
		// Create a new String with the same content as this one (copy constructor semantics).
		return String(*this);
	}
} // namespace PumaType