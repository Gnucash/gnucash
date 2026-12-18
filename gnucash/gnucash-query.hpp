// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <string>
#include <vector>

namespace gnc::query
{
int run (const std::string& file, const std::vector<std::string>& commands);
}
