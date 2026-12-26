// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once

#include "report.hpp"
#include <unordered_set>

namespace gnc::report
{
std::optional<std::string> group_value (Split*, const SortKey&, bool action);
void validate_sort (const TransactionSort&);
std::vector<Split*> sorted_splits (QofBook*, const std::unordered_set<Account*>&,
                                   const std::vector<Period>&, const TransactionSort&);
}
