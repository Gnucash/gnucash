/*
 * gnc-autosave.h -- Functions related to the auto-save feature.
 *
 * Copyright (C) 2007 Christian Stimming <stimming@tuhh.de>
 *
 * This program is free software; you can redistribute it and/or
 * modify it under the terms of the GNU General Public License as
 * published by the Free Software Foundation; either version 2 of
 * the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, see <https://www.gnu.org/licenses/>
 */

#ifndef _GNC_AUTOSAVE_H
#define _GNC_AUTOSAVE_H

#include <gtk/gtk.h>
#include "qof.h"

#ifdef __cplusplus
extern "C" {
#endif

/** Callback that is used to notify the autosave subsystem when the
    QofBook changed its dirty state. */
void gnc_autosave_dirty_handler (QofBook *book, gboolean dirty);

/** Cancels any pending autosave timer or confirmation for the book. */
void gnc_autosave_remove_timer(QofBook *book);

/** Pause the book's autosave, taking ownership only on TRUE. */
gboolean gnc_autosave_pause(QofBook *book);
/** Release an owned pause and optionally rearm its pending work. */
void gnc_autosave_resume(QofBook *book, gboolean reschedule);

/** Whether the current book has a pending autosave question, not a write. */
gboolean gnc_autosave_confirmation_active (void);

#ifdef __cplusplus
}
#endif

#endif
