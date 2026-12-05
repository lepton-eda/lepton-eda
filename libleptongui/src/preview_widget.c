/* Lepton EDA Schematic Capture
 * Copyright (C) 1998-2010 Ales Hvezda
 * Copyright (C) 1998-2016 gEDA Contributors
 * Copyright (C) 2017-2026 Lepton EDA Contributors
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
 */
/*!
 *  \file preview_widget.c
 *
 *  \brief A widget for viewing a symbol or schematic
 */

#include <config.h>

#include <stdio.h>
#ifdef HAVE_STDLIB_H
#include <stdlib.h>
#endif
#ifdef HAVE_STRING_H
#include <string.h>
#endif
#ifdef HAVE_UNISTD_H
#include <unistd.h>
#endif

#include "schematic.h"


struct _SchematicPreviewClass
{
  SchematicCanvasClass parent_class;
};

struct _SchematicPreview
{
  SchematicCanvas parent_instance;

  SchematicWindow *window;

  gchar *filename;
  gchar *buffer;

  gboolean active;
};


enum {
  PROP_FILENAME=1,
  PROP_BUFFER,
  PROP_ACTIVE
};

G_DEFINE_TYPE (SchematicPreview, schematic_preview, SCHEMATIC_TYPE_CANVAS);

static void schematic_preview_set_property (GObject *object,
                                            guint property_id,
                                            const GValue *value,
                                            GParamSpec *pspec);
static void schematic_preview_get_property (GObject *object,
                                            guint property_id,
                                            GValue *value,
                                            GParamSpec *pspec);
static void schematic_preview_dispose (GObject *self);
static void schematic_preview_finalize (GObject *self);


/*! \brief get the filename for the current page
 */
static const char*
schematic_preview_get_page_filename (SchematicPreview *preview)
{
  LeptonPage *page = schematic_canvas_get_page (SCHEMATIC_CANVAS (preview));

  g_return_val_if_fail (page != NULL, "");

  return lepton_page_get_filename (page);
}


static void
schematic_preview_class_init (SchematicPreviewClass *klass)
{
  GObjectClass *gobject_class = G_OBJECT_CLASS (klass);

  gobject_class->set_property = schematic_preview_set_property;
  gobject_class->get_property = schematic_preview_get_property;
  gobject_class->dispose      = schematic_preview_dispose;
  gobject_class->finalize     = schematic_preview_finalize;

  g_object_class_install_property (
    gobject_class, PROP_FILENAME,
    g_param_spec_string ("filename",
                         "",
                         "",
                         NULL,
                         G_PARAM_READWRITE));
  g_object_class_install_property (
    gobject_class, PROP_BUFFER,
    g_param_spec_string ("buffer",
                         "",
                         "",
                         NULL,
                         G_PARAM_WRITABLE));
  g_object_class_install_property(
    gobject_class, PROP_ACTIVE,
    g_param_spec_boolean ("active",
                          "",
                          "",
                          FALSE,
                          G_PARAM_READWRITE));

  g_signal_new ("update-preview",
                G_OBJECT_CLASS_TYPE (klass),
                (GSignalFlags) (G_SIGNAL_RUN_LAST), /*signal_flags */
                0, /*class_offset */
                NULL, /* accumulator */
                NULL, /* accu_data */
                NULL,
                G_TYPE_NONE,
                0 /* n_params */
                );
}


/*! \brief create a new preview widget
 */
GtkWidget*
schematic_preview_new ()
{
  return GTK_WIDGET (g_object_new (SCHEMATIC_TYPE_PREVIEW, NULL));
}


static void
schematic_preview_init (SchematicPreview *preview)
{
  SchematicWindow *preview_w_current;
  preview_w_current = schematic_window_new ();
  schematic_window_set_toplevel (preview_w_current, lepton_toplevel_new ());

  i_vars_set (preview_w_current);

  /* be sure to turn off scrollbars */
  schematic_window_set_scrollbars_flag (preview_w_current, FALSE);

  SchematicOptions *options =
    schematic_window_get_options (preview_w_current);
  /* be sure to turn off the grid */
  schematic_options_set_grid_mode (options, GRID_MODE_NONE);

  /* preview_w_current windows don't have toolbars */
  schematic_window_set_handleboxes (preview_w_current, FALSE);
  schematic_window_set_toolbars (preview_w_current, FALSE);

  schematic_window_set_drawing_area (preview_w_current, GTK_WIDGET (preview));
  schematic_preview_set_window (preview, preview_w_current);

  schematic_preview_set_active (preview, FALSE);
  schematic_preview_init_filename (preview);
  schematic_preview_init_buffer (preview);

  LeptonToplevel *toplevel =
    schematic_window_get_toplevel (preview_w_current);

  schematic_canvas_set_page (SCHEMATIC_CANVAS (preview),
                             lepton_page_new (toplevel, "preview"));

  gtk_widget_set_events (GTK_WIDGET (preview),
                         GDK_EXPOSURE_MASK |
                         GDK_POINTER_MOTION_MASK |
                         GDK_BUTTON_PRESS_MASK
#ifdef ENABLE_GTK3
                         | GDK_SCROLL_MASK
#endif
                         );
}

static void
schematic_preview_set_property (GObject *object,
                                guint property_id,
                                const GValue *value,
                                GParamSpec *pspec)
{
  SchematicPreview *preview = SCHEMATIC_PREVIEW (object);
  SchematicWindow *preview_w_current =
    schematic_preview_get_window (preview);

  g_assert (preview_w_current != NULL);

  switch(property_id) {
      case PROP_FILENAME:
        if (schematic_preview_get_buffer (preview) != NULL)
        {
          schematic_preview_set_buffer (preview, NULL);
          g_object_notify (object, "buffer");
        }
        schematic_preview_set_filename (preview,
                                        (gchar *) g_value_get_string (value));
        break;

      case PROP_BUFFER:
        if (schematic_preview_get_filename (preview) != NULL)
        {
          schematic_preview_set_filename (preview, NULL);
          g_object_notify (object, "filename");
        }
        schematic_preview_set_buffer (preview,
                                      (gchar *) g_value_get_string (value));
        break;

      case PROP_ACTIVE:
        schematic_preview_set_active (preview,
                                      g_value_get_boolean (value));
        g_signal_emit_by_name (preview, "update-preview");
        break;
      default:
        G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
  }

}

static void
schematic_preview_get_property (GObject *object,
                                guint property_id,
                                GValue *value,
                                GParamSpec *pspec)
{
  SchematicPreview *preview = SCHEMATIC_PREVIEW (object);

  switch(property_id) {
      case PROP_FILENAME:
        g_value_set_string (value, schematic_preview_get_page_filename (preview));
        break;

      case PROP_ACTIVE:
        g_value_set_boolean (value, schematic_preview_get_active (preview));
        break;

      default:
        G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
  }
}

static void
schematic_preview_dispose (GObject *self)
{
  SchematicPreview *preview = SCHEMATIC_PREVIEW (self);
  SchematicWindow *preview_w_current =
    schematic_preview_get_window (preview);

  if (preview_w_current != NULL) {
    schematic_window_set_drawing_area (preview_w_current, NULL);

    schematic_window_free (preview_w_current);

    schematic_preview_set_window (preview, NULL);
  }

  G_OBJECT_CLASS (schematic_preview_parent_class)->dispose (self);
}

static void
schematic_preview_finalize (GObject *self)
{
  SchematicPreview *preview = SCHEMATIC_PREVIEW (self);

  schematic_preview_set_filename (preview, NULL);
  schematic_preview_set_buffer (preview, NULL);

  G_OBJECT_CLASS (schematic_preview_parent_class)->finalize (self);
}


/*! \brief Get the field \c active of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Returns the field \c active of a #SchematicPreview instance.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \return The \c active field value.
 */
gboolean
schematic_preview_get_active (SchematicPreview *preview)
{
  g_return_val_if_fail (preview != NULL, FALSE);

  return preview->active;
}


/*! \brief Set the field \c active of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Sets the field \c active of a #SchematicPreview instance to the
 *  given value.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \param [in] val The new value of the field.
 */
void
schematic_preview_set_active (SchematicPreview *preview,
                              gboolean val)
{
  g_return_if_fail (preview != NULL);

  preview->active = val;
}


/*! \brief Get the field \c buffer of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Returns the field \c buffer of a #SchematicPreview instance.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \return The \c buffer field value.
 */
gchar*
schematic_preview_get_buffer (SchematicPreview *preview)
{
  g_return_val_if_fail (preview != NULL, NULL);

  return preview->buffer;
}


/*! \brief Init the field \c buffer of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Init the field \c buffer of the widget \p preview by setting
 *  it to NULL.
 *
 *  \param [in] preview The #SchematicPreview instance.
 */
void
schematic_preview_init_buffer (SchematicPreview *preview)
{
  g_return_if_fail (preview != NULL);

  preview->buffer = NULL;
}


/*! \brief Set the field \c buffer of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Sets the field \c buffer of a #SchematicPreview instance to the
 *  given value.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \param [in] buffer The new value of the \c buffer field.
 */
void
schematic_preview_set_buffer (SchematicPreview *preview,
                              gchar *buffer)
{
  g_return_if_fail (preview != NULL);

  g_free (preview->buffer);

  if (buffer == NULL)
  {
    preview->buffer = NULL;
  }
  else
  {
    preview->buffer = g_strdup (buffer);
  }
}


/*! \brief Get the field \c filename of a #SchematicPreview
 *  instance.
 *
 *  \par Function Description
 *
 *  Returns the field \c filename of a #SchematicPreview instance.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \return The \c filename field value.
 */
gchar*
schematic_preview_get_filename (SchematicPreview *preview)
{
  g_return_val_if_fail (preview != NULL, NULL);

  return preview->filename;
}


/*! \brief Init the field \c filename of a #SchematicPreview
 *  instance.
 *
 *  \par Function Description
 *
 *  Init the field \c filename of the widget \p preview by setting
 *  it to NULL.
 *
 *  \param [in] preview The #SchematicPreview instance.
 */
void
schematic_preview_init_filename (SchematicPreview *preview)
{
  g_return_if_fail (preview != NULL);

  preview->filename = NULL;
}


/*! \brief Set the field \c filename of a #SchematicPreview
 *  instance.
 *
 *  \par Function Description
 *
 *  Sets the field \c filename of a #SchematicPreview instance to
 *  the given value.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \param [in] filename The new value of the \c filename field.
 */
void
schematic_preview_set_filename (SchematicPreview *preview,
                                gchar *filename)
{
  g_return_if_fail (preview != NULL);

  g_free (preview->filename);

  if (filename == NULL)
  {
    preview->filename = NULL;
  }
  else
  {
    preview->filename = g_strdup (filename);
  }
}


/*! \brief Get the field \c window of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Returns the field \c window of a #SchematicPreview instance.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \return The value of the field.
 */
SchematicWindow*
schematic_preview_get_window (SchematicPreview *preview)
{
  g_return_val_if_fail (preview != NULL, NULL);

  return preview->window;
}


/*! \brief Set the field \c window of a #SchematicPreview instance.
 *
 *  \par Function Description
 *
 *  Sets the field \c window of a #SchematicPreview instance to the
 *  given value.
 *
 *  \param [in] preview The #SchematicPreview instance.
 *  \param [in] window The new value of the \c window field.
 */
void
schematic_preview_set_window (SchematicPreview *preview,
                              SchematicWindow* window)
{
  g_return_if_fail (preview != NULL);

  preview->window = window;
}
