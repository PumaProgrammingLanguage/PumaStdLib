#ifndef PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP
#define PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP

#pragma once

#include "Character.hpp"
#include <cstddef>
#include <cstdint>
#include <iterator>

namespace PumaType
{
	class Utf8CodePointIterator
	{
	public:
		using iterator_category = std::forward_iterator_tag;
		using value_type = Character;
		using difference_type = std::ptrdiff_t;
		using pointer = const Character*;
		using reference = Character;

		Utf8CodePointIterator() = default;
		Utf8CodePointIterator(const uint8_t* cur, const uint8_t* end) noexcept;

		Character operator*() const noexcept;
		Utf8CodePointIterator& operator++() noexcept;
		Utf8CodePointIterator operator++(int) noexcept;
		bool operator==(const Utf8CodePointIterator& other) const noexcept;
		bool operator!=(const Utf8CodePointIterator& other) const noexcept;

	private:
		const uint8_t* cur_ = nullptr;
		const uint8_t* end_ = nullptr;

		struct Decoded
		{
			Character character;
			std::ptrdiff_t bytes;
		};

		static Decoded decode_at(const uint8_t* p, const uint8_t* end) noexcept;
	};
}

#endif // PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP
