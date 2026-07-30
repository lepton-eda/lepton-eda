/*! \file
 * Function prototypes for the libleptonattrib library.
 */

G_BEGIN_DECLS

/* attrib.c */

const char*
attrib_gtksheet_state_to_string (int val);

int
attrib_gtksheet_state_from_string (char *s);

/* ------------- x_dialog.c ------------- */

void x_dialog_unimplemented_feature();
void x_dialog_fatal_error(const gchar *string, gint return_code);

/* ------------- x_window.c ------------- */
int
attrib_run (gpointer activate_callback,
            LeptonToplevel *toplevel);
GtkWidget*
attrib_window_menubar_new (GtkWidget *window);

GtkWidget*
attrib_window_new (gpointer app);

void
attrib_window_set_menu_callback (char *name,
                                 GCallback callback);
GtkWidget*
separator_new ();

G_END_DECLS
