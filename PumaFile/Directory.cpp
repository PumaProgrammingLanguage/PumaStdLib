// PumaFile.Directory : Defines directory manipulation functions for the Puma programming language.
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
#include "Directory.hpp"
#include <filesystem>
#include <string>
#include <algorithm>

using namespace std;

namespace PumaFile
{
	namespace Directory
	{
		// Get current working directory - normalized to forward slashes
        PumaType::String GetCurrentDirectory() noexcept
		{
			error_code ec;
			const filesystem::path path = filesystem::current_path(ec);
			// On error, return empty string
			if (ec)
			{
				return PumaType::String();
			}

			// Normalize to forward slashes - Puma does not support backslashes
			string normalizedPath = path.string();
			replace(normalizedPath.begin(), normalizedPath.end(), '\\', '/');
          // Return as PumaType::String
			return PumaType::String(normalizedPath.data(), normalizedPath.size());
		}

		// Set current working directory - normalized to forward slashes
		bool SetCurrentDirectory(const PumaType::String& path) noexcept
		{
			const size_t pathSize = path.Size();
			// Empty path is invalid
			if (pathSize == 0)
			{
				return false;
			}
			// All modern day OSes support forward slashes, so normalize for portable code
			string native(path.ToUTF8(), path.ToUTF8() + path.Size());
			replace(native.begin(), native.end(), '\\', '/');
			// Set current path
			error_code ec;
			filesystem::current_path(native, ec);
			// Return success status
			return !ec;
		}
	} // namespace Directory
} // namespace PumaFile