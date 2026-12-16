#ifndef PUMA_TYPE_UTF8_CODE_POINTS_HPP
#define PUMA_TYPE_UTF8_CODE_POINTS_HPP

#pragma once

#include "Utf8CodePointIterator.hpp"
#include <string_view>

namespace PumaType
{
    class Utf8CodePoints
    {
    public:
        explicit Utf8CodePoints(std::string_view sv) noexcept;

        Utf8CodePointIterator begin() const noexcept;
        Utf8CodePointIterator end() const noexcept;

    private:
        std::string_view sv_;
    };
}

#endif // PUMA_TYPE_UTF8_CODE_POINTS_HPP
