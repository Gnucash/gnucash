// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <gtk/gtk.h>
#include "gnc-plugin-page.h"

G_BEGIN_DECLS
GType gnc_plugin_page_native_report_get_type (void);
G_END_DECLS

#ifdef __cplusplus
#include "native/report.hpp"
GncPluginPage* gnc_plugin_page_native_report_new (gnc::report::Options options);
#endif
