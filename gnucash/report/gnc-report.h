/********************************************************************
 * gnc-report.h -- C functions for reports.                         *
 *                                                                  *
 * Copyright (C) 2001 Linux Developers Group                        *
 * Copyright (C) 2006 Chris Shoemaker <c.shoemaker@cox.net>         *
 *                                                                  *
 * This program is free software; you can redistribute it and/or    *
 * modify it under the terms of the GNU General Public License as   *
 * published by the Free Software Foundation; either version 2 of   *
 * the License, or (at your option) any later version.              *
 *                                                                  *
 * This program is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY; without even the implied warranty of   *
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the    *
 * GNU General Public License for more details.                     *
 *                                                                  *
 * You should have received a copy of the GNU General Public License*
 * along with this program; if not, see                             *
 * <https://www.gnu.org/licenses/>                                  *
 ********************************************************************/

#ifndef GNC_REPORT_H
#define GNC_REPORT_H

#include "gnc-report-core.h"
#include <libguile.h>
#ifdef __cplusplus
extern "C"
{
#endif

/**
 * @param report The SCM version of the report.
 * @return a caller-owned copy of the name of the report, or NULL if report
 * is invalid.
 **/
gchar* gnc_report_name(SCM report);

/* returns #f if the report id cannot be found */
SCM gnc_report_find(gint id);

gint gnc_report_add(SCM report);

#ifdef __cplusplus
} //extern "C"
/**
 * Obtain a GncOptionDB* from Scheme
 *
 * When report or stylesheet options are generated in Scheme the GncObjectDB is
 * wrapped in a std::unique_ptr and then in a Guile SMOB by SWIG. The GUI code
 * needs a reference to the GncObjectDB and we don't want to introduce swig
 * library dependencies.
 *
 * @param dispatch The scheme dispatch function returned by gnc:new-options
 * @return GncOptiondDB* Do not free this pointer!
 */
GncOptionDB* gnc_get_optiondb_from_dispatcher(SCM dispatcher);
#endif
#endif
