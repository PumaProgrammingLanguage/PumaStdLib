#ifndef PUMA_TYPE_UTF8_CHAR_HPP
#define PUMA_TYPE_UTF8_CHAR_HPP

#pragma once

#include <array>
#include <compare>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <ostream>
#include <string_view>

namespace PumaType
{
	inline constexpr std::array<std::uint8_t, 32> utf8char_size_table = {
		1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
		1, 1, 1, 1, 1, 1, 1, 1,
		2, 2, 2, 2,
		3, 3,
		4,
		1
	};

	struct Utf8Char
	{
		char bytes[4] = { 0, 0, 0, 0 };
		// Set by the iterator when a leading byte is truncated at the end of a view.
		bool truncated = false;

		constexpr std::size_t size() const noexcept
		{
			return truncated ? 1
				: utf8char_size_table[static_cast<unsigned char>(bytes[0]) >> 3];
		}

		constexpr std::size_t length() const noexcept
		{
			return bytes[0] == '\0' ? 0 : 1;
		}

		constexpr const char* data() const noexcept { return bytes; }
		constexpr std::string_view view() const noexcept { return { bytes, size() }; }

		friend constexpr bool operator==(const Utf8Char& a, const Utf8Char& b) noexcept
		{
			return a.view() == b.view();
		}

		friend constexpr auto operator<=>(const Utf8Char& a, const Utf8Char& b) noexcept
		{
			return a.view() <=> b.view();
		}

		friend constexpr bool operator==(const Utf8Char& ch, std::string_view sv) noexcept
		{
			return ch.view() == sv;
		}

		friend constexpr auto operator<=>(const Utf8Char& ch, std::string_view sv) noexcept
		{
			return ch.view() <=> sv;
		}

		friend std::ostream& operator<<(std::ostream& os, const Utf8Char& ch)
		{
			return os.write(ch.data(), static_cast<std::streamsize>(ch.size()));
		}
	};

	class Utf8CharIterator
	{
	public:
		using iterator_category = std::forward_iterator_tag;
		using value_type = Utf8Char;
		using difference_type = std::ptrdiff_t;
		using pointer = const Utf8Char*;
		using reference = Utf8Char;

		Utf8CharIterator() = default;
		constexpr Utf8CharIterator(const char* cur, const char* end) noexcept : cur_(cur), end_(end) {}

		constexpr Utf8Char operator*() const noexcept
		{
			Utf8Char out{};
			if (cur_ == end_) return out;

			const std::size_t n = next_size();
			for (std::size_t i = 0; i < n; ++i) out.bytes[i] = cur_[i];
			if (n != utf8char_size_table[static_cast<unsigned char>(cur_[0]) >> 3]) {
				out.truncated = true;
			}
			return out;
		}

		constexpr Utf8CharIterator& operator++() noexcept
		{
			if (cur_ != end_) cur_ += next_size();
			return *this;
		}

		constexpr Utf8CharIterator operator++(int) noexcept
		{
			Utf8CharIterator tmp = *this;
			++(*this);
			return tmp;
		}

		friend constexpr bool operator==(const Utf8CharIterator& a, const Utf8CharIterator& b) noexcept
		{
			return a.cur_ == b.cur_;
		}

	private:
		constexpr std::size_t next_size() const noexcept
		{
			const std::size_t n = utf8char_size_table[static_cast<unsigned char>(*cur_) >> 3];
			return n > static_cast<std::size_t>(end_ - cur_) ? 1 : n;
		}

		const char* cur_ = nullptr;
		const char* end_ = nullptr;
	};

	struct Utf8CharView
	{
		std::string_view sv;

		constexpr Utf8CharIterator begin() const noexcept { return { sv.data(), end_data() }; }
		constexpr Utf8CharIterator end() const noexcept { return { end_data(), end_data() }; }
		constexpr std::size_t size() const noexcept { return sv.size(); }

		constexpr std::size_t length() const noexcept
		{
			std::size_t count = 0;
			for (auto it = begin(); it != end(); ++it) ++count;
			return count;
		}

		constexpr bool empty() const noexcept { return sv.empty(); }

	private:
		constexpr const char* end_data() const noexcept
		{
			return sv.empty() ? sv.data() : sv.data() + sv.size();
		}
	};
}

#endif // PUMA_TYPE_UTF8_CHAR_HPP
