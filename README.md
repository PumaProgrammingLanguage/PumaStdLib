Projects for defining the Puma standard libaries.

`PumaType::StringIterator` iterates over UTF-8 code points in a `PumaType::String`.
It validates complete sequences and replaces each maximal subpart
of an ill-formed sequence with U+FFFD, following Unicode's recommended
substitution practice. Iteration resumes immediately after the maximal subpart
and does not modify the underlying bytes. `String::Length()` counts the
resulting elements, including replacements.
