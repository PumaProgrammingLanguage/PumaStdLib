#include "pch.h"
#include "Utf8CodePoints.hpp"

namespace PumaType
{
    Utf8CodePoints::Utf8CodePoints(std::basic_string_view<uint8_t> sv) noexcept
        : sv_(sv)
    {
    }

    Utf8CodePointIterator Utf8CodePoints::begin() const noexcept
    {
        const uint8_t* end = sv_.empty() ? sv_.data() : sv_.data() + sv_.size();
        return Utf8CodePointIterator(sv_.data(), end);
    }

    Utf8CodePointIterator Utf8CodePoints::end() const noexcept
    {
        const uint8_t* end = sv_.empty() ? sv_.data() : sv_.data() + sv_.size();
        return Utf8CodePointIterator(end, end);
    }
}
