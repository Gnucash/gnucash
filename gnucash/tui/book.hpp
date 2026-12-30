// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <algorithm>
#include <optional>
#include <string>
#include <vector>
#include <gnc-engine.h>
#include <Account.hpp>
#include <Transaction.h>
#include <Split.h>
#include <gnc-commodity.h>

int browse (Account *, std::string, std::string, std::string, bool);
