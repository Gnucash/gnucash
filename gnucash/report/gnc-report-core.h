// SPDX-License-Identifier: GPL-2.0-or-later
#pragma once
#include <glib.h>

G_BEGIN_DECLS

#define SAVED_REPORTS_FILE "saved-reports-2.8"
#define SAVED_REPORTS_FILE_OLD_REV "saved-reports-2.4"

/** Initialize report library.
 *
 *  Should be called once before using any of its features.
 */
void gnc_report_init(void);

gint gnc_report_id_string_to_report_id (const char *id_string);

gboolean gnc_run_report_with_error_handling(gint report_id,
                                            gchar** data,
                                            gchar** errmsg);

gboolean gnc_run_report_id_string_with_error_handling(const char* id_string,
                                                      char** data,
                                                      gchar** errmsg);

void gnc_report_remove_by_id(gint id);

void gnc_reports_flush_global(void);

void gnc_reports_foreach (GHFunc func, gpointer user_data);

gchar* gnc_get_default_report_font_family(void);

gboolean gnc_saved_reports_backup(void);

gboolean gnc_saved_reports_write_to_file(const gchar* report_def, gboolean overwrite);

G_END_DECLS
