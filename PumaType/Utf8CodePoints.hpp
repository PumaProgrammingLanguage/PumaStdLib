#ifndef PUMA_TYPE_UTF8_CODE_POINTS_HPP
#define PUMA_TYPE_UTF8_CODE_POINTS_HPP

#pragma once

#include "Utf8CodePointIterator.hpp"
#include <cstdint>
#include <string_view>

namespace PumaType
{
    class Utf8CodePoints
    {
    public:
        explicit Utf8CodePoints(std::basic_string_view<uint8_t> sv) noexcept;

        Utf8CodePointIterator begin() const noexcept;
        Utf8CodePointIterator end() const noexcept;

    private:
        std::basic_string_view<uint8_t> sv_;
    };
}

#endif // PUMA_TYPE_UTF8_CODE_POINTS_HPP
