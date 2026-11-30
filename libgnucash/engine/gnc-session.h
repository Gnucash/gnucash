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
 *                                                                  *
\********************************************************************/


#include "qof.h"

#ifdef __cplusplus
extern "C" {
#endif

QofSession * gnc_get_current_session (void);
void gnc_clear_current_session(void);
void gnc_set_current_session (QofSession *session);
gboolean gnc_current_session_exist(void);

/** Return the current-session generation without creating a session.
 *  It changes whenever the current session is installed or cleared.
 */
guint64 gnc_get_current_session_generation (void);

/** Detach and transfer ownership of the current session, without destroying it. */
QofSession *gnc_steal_current_session (void);

#ifdef __cplusplus
}
#endif
