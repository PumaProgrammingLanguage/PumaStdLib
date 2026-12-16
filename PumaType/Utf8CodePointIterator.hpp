#ifndef PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP
#define PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP

#pragma once

#include <cstddef>
#include <cstdint>
#include <iterator>

namespace PumaType
{
	class Utf8CodePointIterator
	{
	public:
		using iterator_category = std::forward_iterator_tag;
		using value_type = char32_t;
		using difference_type = std::ptrdiff_t;
		using pointer = const char32_t*;
		using reference = char32_t;

		Utf8CodePointIterator() = default;
		Utf8CodePointIterator(const char* cur, const char* end) noexcept;

		char32_t operator*() const noexcept;
		Utf8CodePointIterator& operator++() noexcept;
		Utf8CodePointIterator operator++(int) noexcept;
		bool operator==(const Utf8CodePointIterator& other) const noexcept;
		bool operator!=(const Utf8CodePointIterator& other) const noexcept;

	private:
		const char* cur_ = nullptr;
		const char* end_ = nullptr;

		struct Decoded
		{
			char32_t cp;
			std::ptrdiff_t bytes;
		};

		static Decoded decode_at(const char* p, const char* end) noexcept;
	};
}

#endif // PUMA_TYPE_UTF8_CODE_POINT_ITERATOR_HPP
