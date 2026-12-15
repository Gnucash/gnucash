/********************************************************************\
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
\********************************************************************/
/** @addtogroup Import_Export
    @{ */
/** @file import-match-picker.h
   @brief The transaction match picker dialog interface
   @author Copyright (C) 2002 Benoit Grégoire
*/

#ifndef GNC_GEN_MATCH_PICKER_H
#define GNC_GEN_MATCH_PICKER_H

#ifdef __cplusplus
extern "C" {
#endif

#include "import-backend.h"
#include "import-pending-matches.h"

/** The matcher must destroy the picker before releasing its transaction data. */
GtkWidget* gnc_import_match_picker_new (GtkWindow* parent,
                                        GNCImportTransInfo* transaction,
                                        GNCImportPendingMatches* pending_matches);

/** Apply an accepted selection and return the transaction if its match changed. */
GNCImportTransInfo* gnc_import_match_picker_finish (GtkDialog* dialog, int response);

/** @} */
#ifdef __cplusplus
}
#endif

#endif
