#ifndef PUMA_TYPE_CHARACTER_HPP
#define PUMA_TYPE_CHARACTER_HPP

#pragma once

#include <cstdint>

namespace PumaType
{
    // Forward declaration to avoid circular include with String.hpp
    union String;

    // Represents a UTF-8 character (code point) as a sequence of up to 4 bytes.
    union Character
    {
    public:
        // Lifetime
        Character() noexcept;
        Character(const Character& source) noexcept;
        Character(const uint8_t* data) noexcept;
        ~Character() noexcept;

        // Assignment
        Character& operator=(const Character& source) noexcept;

        // Convert this UTF-8 character into a Puma String.
        String ToString() const noexcept;

        // Returns a pointer to the UTF-8 bytes of the string.
        // Do not delete the returned pointer; it is managed by the String class.
        // The returned pointer is valid as long as the String object is alive and not modified.
        // Return string that is not NUL-terminated; use Size() to determine the length in bytes.
        const uint8_t* ToUTF8() const noexcept;

		// Returns the number of bytes in the UTF‑8 code unit sequence stored in this Character.
        const uint8_t GetCharSize() const noexcept;

        // Returns the number of bytes in the UTF‑8 code unit sequence starting with 'c'.
        // Invalid leading bytes and continuation bytes return 1.
        static const uint8_t GetCharSize(const uint8_t c)  noexcept;

    private:
        // Raw 4-byte representation (e.g., UTF-8 bytes)
        uint8_t  codeUnits[4];
        // Packed 32-bit representation of the same 4 bytes
		//     Don't assume that the compiler will pack the bytes in the same order as codeUnits.
		//     Use the codeUnits array for proper byte order and indexing.
        //     Use the packedValue for fast copying.
        uint32_t packedValue;
    };
} // namespace PumaType

#endif // PUMA_TYPE_CHARACTER_HPP