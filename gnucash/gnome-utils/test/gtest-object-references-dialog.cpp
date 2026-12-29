/* Tests for object reference dialog construction and responses.
 * SPDX-License-Identifier: GPL-2.0-or-later
 */
#include <config.h>
#include <gtk/gtk.h>
#include <glib/gstdio.h>
#include <gtest/gtest.h>
#include <filesystem>
#include <clocale>
#include <libintl.h>
#include "qofinstance.h"
#include "dialog-object-references.h"
#include "gnc-path.h"

namespace
{
static bool s_have_display = false;

#ifdef GNC_TEST_INCOMPLETE_TEMPLATE
static gchar *s_directory = nullptr;

class ObjectReferencesTemplateTest : public ::testing::Test
{
protected:
    void SetUp () override
    {
        if (!s_have_display)
            GTEST_SKIP () << "Object references template test requires a GTK display";
    }

    void TearDown () override
    {
        auto windows = gtk_window_list_toplevels ();
        for (auto node = windows; node; node = node->next)
            gtk_widget_destroy (GTK_WIDGET (node->data));
        g_list_free (windows);
    }
};

TEST_F (ObjectReferencesTemplateTest, ShowsDefaultMessage)
{
    constexpr bool incomplete = GNC_TEST_INCOMPLETE_TEMPLATE;
    if (incomplete)
    {
        g_autofree auto ui_directory = gnc_path_get_gtkbuilderdir ();
        g_autoptr(GFile) root = g_file_new_for_path (s_directory);
        g_autoptr(GFile) target = g_file_new_for_path (ui_directory);
        ASSERT_TRUE (g_file_has_prefix (target, root));
        ASSERT_EQ (g_mkdir_with_parents (ui_directory, 0700), 0);
        g_autofree auto filename = g_build_filename (ui_directory, "dialog-object-references.glade", nullptr);
        ASSERT_TRUE (g_file_set_contents (filename,
            "<interface><template class=\"GncObjectReferencesDialog\" parent=\"GtkDialog\">"
            "<child internal-child=\"vbox\"><object class=\"GtkBox\">"
            "<child><object class=\"GtkButton\" id=\"lbl_explanation\"/></child>"
            "<child><object class=\"GtkBox\" id=\"hbox_list\"/></child>"
            "</object></child></template></interface>",
            -1, nullptr));
    }

    // Loading fails once per class; widget initialization fails per instance.
    static bool first_show = true;
    if (incomplete || first_show)
        g_test_expect_message ("gnc.gui", G_LOG_LEVEL_WARNING,
            incomplete ? "*Could not initialize object references dialog template*"
                       : "*Could not load object references dialog:*");
    gnc_ui_object_references_show ("The list below shows the objects that use this item.", nullptr);
    g_test_assert_expected_messages ();
    first_show = false;

    auto windows = gtk_window_list_toplevels ();
    auto count = g_list_length (windows);
    auto message = windows ? GTK_WIDGET (windows->data) : nullptr;
    g_list_free (windows);
    ASSERT_EQ (count, 1u);
    ASSERT_TRUE (GTK_IS_MESSAGE_DIALOG (message));
    EXPECT_TRUE (gtk_widget_get_visible (message));
    EXPECT_TRUE (gtk_window_get_modal (GTK_WINDOW (message)));
    g_autofree gchar *secondary_text = nullptr;
    g_object_get (message, "secondary-text", &secondary_text, nullptr);
    EXPECT_STREQ (secondary_text, "This item cannot be deleted because other objects refer to it.");
    gtk_dialog_response (GTK_DIALOG (message), GTK_RESPONSE_CLOSE);
    windows = gtk_window_list_toplevels ();
    EXPECT_EQ (windows, nullptr);
    g_list_free (windows);
}

#else
struct NamedInstance
{
    QofInstance parent;
    const char *name;
};
struct NamedInstanceClass { QofInstanceClass parent; };
G_DEFINE_TYPE (NamedInstance, named_instance, QOF_TYPE_INSTANCE)

static gchar *
named_instance_display_name (const QofInstance *instance)
{
    return g_strdup (reinterpret_cast<const NamedInstance*> (instance)->name);
}

static void
named_instance_class_init (NamedInstanceClass *klass)
{
    QOF_INSTANCE_CLASS (klass)->get_display_name = named_instance_display_name;
}

static void
named_instance_init ([[maybe_unused]] NamedInstance *instance)
{
}

GtkWidget *
find_child (GtkWidget *widget, GType type)
{
    if (g_type_is_a (G_OBJECT_TYPE (widget), type))
        return widget;
    if (!GTK_IS_CONTAINER (widget) || (type == GTK_TYPE_LABEL && GTK_IS_BUTTON (widget)))
        return nullptr;
    auto children = gtk_container_get_children (GTK_CONTAINER (widget));
    GtkWidget *result = nullptr;
    for (auto node = children; node && !result; node = node->next)
        result = find_child (GTK_WIDGET (node->data), type);
    g_list_free (children);
    return result;
}

class ObjectReferencesDialogTest : public ::testing::Test
{
protected:
    GtkWidget *dialog = nullptr;
    GList *objects = nullptr;

    void SetUp () override
    {
        if (!s_have_display)
            GTEST_SKIP () << "Object references dialog requires a GTK display";
    }
    void TearDown () override
    {
        if (dialog)
            gtk_widget_destroy (dialog);
        clear_objects ();
    }
    void clear_objects ()
    {
        g_list_free_full (objects, g_object_unref);
        objects = nullptr;
    }
    void add_object (const char *name)
    {
        auto object = static_cast<NamedInstance*> (g_object_new (named_instance_get_type (), nullptr));
        object->name = name;
        objects = g_list_append (objects, object);
    }
    void create ()
    {
        dialog = GTK_WIDGET (g_object_new (GNC_TYPE_OBJECT_REFERENCES_DIALOG,
                                          "explanation", "These objects refer to this account.",
                                          "object-list", objects, nullptr));
    }
};

TEST_F (ObjectReferencesDialogTest, DisplaysExplanationAndOrderedNames)
{
    for (const auto name : {"Invoice B", "Rechnung Ä", "Invoice B"})
        add_object (name);
    create ();
    auto label = find_child (dialog, GTK_TYPE_LABEL);
    ASSERT_NE (label, nullptr);
    EXPECT_STREQ (gtk_label_get_text (GTK_LABEL (label)), "These objects refer to this account.");
    auto view = find_child (dialog, GTK_TYPE_TREE_VIEW);
    ASSERT_NE (view, nullptr);
    auto model = gtk_tree_view_get_model (GTK_TREE_VIEW (view));
    ASSERT_EQ (gtk_tree_model_iter_n_children (model, nullptr), 3);
    GtkTreeIter iter;
    ASSERT_TRUE (gtk_tree_model_get_iter_first (model, &iter));
    for (const auto expected : {"Invoice B", "Rechnung Ä", "Invoice B"})
    {
        gchar *actual = nullptr;
        gtk_tree_model_get (model, &iter, 0, &actual, -1);
        EXPECT_STREQ (actual, expected);
        g_free (actual);
        gtk_tree_model_iter_next (model, &iter);
    }
    EXPECT_STREQ (gtk_window_get_title (GTK_WINDOW (dialog)), "Object references");
    EXPECT_STREQ (gtk_widget_get_name (dialog), "gnc-id-object-reference");
    EXPECT_NE (gtk_dialog_get_widget_for_response (GTK_DIALOG (dialog), 0), nullptr);
}

TEST_F (ObjectReferencesDialogTest, CopiesNamesBeforeCallerReleasesObjects)
{
    add_object ("Owned row");
    create ();
    clear_objects ();
    auto view = find_child (dialog, GTK_TYPE_TREE_VIEW);
    ASSERT_NE (view, nullptr);
    auto model = gtk_tree_view_get_model (GTK_TREE_VIEW (view));
    GtkTreeIter iter;
    ASSERT_TRUE (gtk_tree_model_get_iter_first (model, &iter));
    gchar *actual = nullptr;
    gtk_tree_model_get (model, &iter, 0, &actual, -1);
    EXPECT_STREQ (actual, "Owned row");
    g_free (actual);
}

TEST_F (ObjectReferencesDialogTest, EmptyList)
{
    create ();
    auto view = find_child (dialog, GTK_TYPE_TREE_VIEW);
    ASSERT_NE (view, nullptr);
    EXPECT_EQ (gtk_tree_model_iter_n_children (gtk_tree_view_get_model (GTK_TREE_VIEW (view)), nullptr), 0);
}

GtkWidget *
find_reference_dialog ()
{
    auto windows = gtk_window_list_toplevels ();
    GtkWidget *found = nullptr;
    for (auto node = windows; node; node = node->next)
        if (GNC_IS_OBJECT_REFERENCES_DIALOG (node->data))
            found = GTK_WIDGET (node->data);
    g_list_free (windows);
    return found;
}

static gboolean
close_nested_dialog (gpointer data)
{
    *static_cast<bool*> (data) = true;
    if (auto dialog = find_reference_dialog ())
        gtk_dialog_response (GTK_DIALOG (dialog), 0);
    return G_SOURCE_REMOVE;
}

static void
count_destroy ([[maybe_unused]] GtkWidget *widget, gpointer data)
{
    ++*static_cast<unsigned*> (data);
}

class ObjectReferencesPresentationTest : public ::testing::Test
{
protected:
    GtkWidget *dialog = nullptr;
    unsigned destroy_count = 0;

    void SetUp () override
    {
        if (!s_have_display)
            GTEST_SKIP () << "Object references dialog presentation requires a GTK display";
    }

    bool show ()
    {
        bool nested = false;
        auto source = g_idle_add (close_nested_dialog, &nested);
        gnc_ui_object_references_show ("Referenced objects", nullptr);
        if (!nested)
            g_source_remove (source);
        dialog = find_reference_dialog ();
        if (dialog)
        {
            g_object_ref (dialog);
            g_signal_connect (dialog, "destroy", G_CALLBACK (count_destroy), &destroy_count);
        }
        return !nested;
    }

    void TearDown () override
    {
        if (dialog)
        {
            if (!destroy_count)
                gtk_widget_destroy (dialog);
            g_object_unref (dialog);
        }
    }
};

TEST_F (ObjectReferencesPresentationTest, ReturnsBeforeResponse)
{
    ASSERT_TRUE (show ());
    ASSERT_NE (dialog, nullptr);
    EXPECT_TRUE (gtk_widget_get_visible (dialog));
    EXPECT_EQ (destroy_count, 0u);
}

TEST_F (ObjectReferencesPresentationTest, ModalAfterShow)
{
    ASSERT_TRUE (show ());
    ASSERT_NE (dialog, nullptr);
    EXPECT_TRUE (gtk_window_get_modal (GTK_WINDOW (dialog)));
}

TEST_F (ObjectReferencesPresentationTest, OkDestroysOnce)
{
    ASSERT_TRUE (show ());
    ASSERT_NE (dialog, nullptr);
    gtk_dialog_response (GTK_DIALOG (dialog), 0);
    EXPECT_EQ (destroy_count, 1u);
    EXPECT_EQ (find_reference_dialog (), nullptr);
}

TEST_F (ObjectReferencesPresentationTest, WindowCloseDestroysOnce)
{
    ASSERT_TRUE (show ());
    ASSERT_NE (dialog, nullptr);
    gtk_window_close (GTK_WINDOW (dialog));
    for (unsigned attempt = 0; !destroy_count && attempt < 100; ++attempt)
    {
        g_main_context_iteration (nullptr, FALSE);
        g_usleep (1000);
    }
    EXPECT_EQ (destroy_count, 1u);
    EXPECT_EQ (find_reference_dialog (), nullptr);
}

TEST (ObjectReferencesConstructionTest, PreservesTemplatePresentation)
{
    if (!s_have_display)
        GTEST_SKIP () << "Object references dialog construction requires a GTK display";
    auto dialog = GTK_WIDGET (g_object_new (GNC_TYPE_OBJECT_REFERENCES_DIALOG, nullptr));
    EXPECT_STREQ (gtk_window_get_title (GTK_WINDOW (dialog)), "Object references");
    EXPECT_STREQ (gtk_widget_get_name (dialog), "gnc-id-object-reference");
    EXPECT_NE (gtk_dialog_get_widget_for_response (GTK_DIALOG (dialog), 0), nullptr);
    gtk_widget_destroy (dialog);
}
#endif
}

int
main (int argc, char **argv)
{
    ::testing::InitGoogleTest (&argc, argv);
    gtk_disable_setlocale ();
    if (!std::setlocale (LC_ALL, "C"))
        return 1;
    auto locale_directory = gnc_path_get_localedir ();
    bindtextdomain ("gnucash", locale_directory);
    bind_textdomain_codeset ("gnucash", "UTF-8");
    g_free (locale_directory);

#ifdef GNC_TEST_INCOMPLETE_TEMPLATE
    // Set the test prefix once, before GTK can start worker threads.
    s_directory = g_dir_make_tmp ("gnc-object-references-XXXXXX", nullptr);
    if (!s_directory)
        return 1;
    if (!g_setenv ("GNC_UNINSTALLED", "YES", TRUE) ||
        !g_setenv ("GNC_BUILDDIR", s_directory, TRUE))
    {
        g_rmdir (s_directory);
        g_free (s_directory);
        return 1;
    }
#endif
    s_have_display = gtk_init_check (nullptr, nullptr);
    auto result = RUN_ALL_TESTS ();
#ifdef GNC_TEST_INCOMPLETE_TEMPLATE
    std::error_code error;
    std::filesystem::remove_all (s_directory, error);
    g_free (s_directory);
    if (error)
    {
        g_printerr ("Could not remove test directory: %s\n", error.message ().c_str ());
        return 1;
    }
#endif
    return result;
}
