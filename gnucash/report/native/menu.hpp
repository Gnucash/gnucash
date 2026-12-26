// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <gio/gio.h>

namespace gnc::report
{
void insert_menu (GMenu* parent, int position, const char* title, const char* open_label);
void remove_menu (GMenu* parent);
}
