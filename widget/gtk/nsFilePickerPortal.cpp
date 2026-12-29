/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */
#include "nsFilePicker.h"
#include "nsIFile.h"
#include "nsIFileURL.h"
#include "nsIWidget.h"
#include "nsNetUtil.h"
#include "nsReadableUtils.h"
#ifdef MOZ_X11
#include <gdk/gdkx.h>
#endif

using namespace mozilla;

GVariant*
nsFilePicker::PortalFilter(uint32_t i)
{
  GVariantBuilder patterns;
  g_variant_builder_init(&patterns, G_VARIANT_TYPE("a(us)"));
  gchar** globs = g_strsplit(mFilters[i].get(), ";", -1);
  for (gchar** glob = globs; *glob; ++glob) {
    // Match GTK's case-insensitive file-extension filters.
    nsAutoCString pattern;
    for (const char* c = g_strstrip(*glob); *c; ++c) {
      if (g_ascii_isalpha(*c)) {
        pattern.Append('[');
        pattern.Append(g_ascii_tolower(*c));
        pattern.Append(g_ascii_toupper(*c));
        pattern.Append(']');
      } else {
        pattern.Append(*c);
      }
    }
    g_variant_builder_add(&patterns, "(us)", 0u, pattern.get());
  }
  g_strfreev(globs);
  const nsCString& name =
    mFilterNames[i].IsEmpty() ? mFilters[i] : mFilterNames[i];
  return g_variant_new(
    "(s@a(us))", name.get(), g_variant_builder_end(&patterns));
}

void
nsFilePicker::OpenPortal(nsIFilePickerShownCallback* callback)
{
  GVariantBuilder options;
  g_variant_builder_init(&options, G_VARIANT_TYPE_VARDICT);
  g_variant_builder_add(&options, "{sv}", "modal", g_variant_new_boolean(TRUE));
  if (mMode != modeSave) {
    g_variant_builder_add(&options,
                          "{sv}",
                          "multiple",
                          g_variant_new_boolean(mMode == modeOpenMultiple));
    g_variant_builder_add(&options,
                          "{sv}",
                          "directory",
                          g_variant_new_boolean(mMode == modeGetFolder));
  } else if (!mDefault.IsEmpty()) {
    g_variant_builder_add(
      &options,
      "{sv}",
      "current_name",
      g_variant_new_string(NS_ConvertUTF16toUTF8(mDefault).get()));
  }
  if (!mOkButtonLabel.IsEmpty()) {
    g_variant_builder_add(
      &options,
      "{sv}",
      "accept_label",
      g_variant_new_string(NS_ConvertUTF16toUTF8(mOkButtonLabel).get()));
  }
  nsIFile* directory =
    mDisplayDirectory ? mDisplayDirectory.get() : mPrevDisplayDirectory;
  if (directory) {
    nsAutoCString path;
    if (NS_SUCCEEDED(directory->GetNativePath(path)))
      g_variant_builder_add(&options,
                            "{sv}",
                            "current_folder",
                            g_variant_new_bytestring(path.get()));
  }
  GVariantBuilder filters;
  g_variant_builder_init(&filters, G_VARIANT_TYPE("a(sa(us))"));
  for (uint32_t i = 0; i < mFilters.Length(); ++i) {
    GVariant* filter = PortalFilter(i);
    g_variant_builder_add_value(&filters, filter);
    if (mSelectedType == int32_t(i))
      g_variant_builder_add(&options, "{sv}", "current_filter", filter);
  }
  g_variant_builder_add(
    &options, "{sv}", "filters", g_variant_builder_end(&filters));

  nsAutoCString parent;
  mPortalParent =
    mParentWidget
      ? GTK_WIDGET(mParentWidget->GetNativeData(NS_NATIVE_SHELLWIDGET))
      : nullptr;
  if (mPortalParent) {
    g_object_ref(mPortalParent);
#ifdef MOZ_X11
    GdkWindow* window = gtk_widget_get_window(mPortalParent);
    if (window
#if MOZ_WIDGET_GTK == 3
        && GDK_IS_X11_DISPLAY(gdk_window_get_display(window))
#endif
    ) {
      gchar* handle = g_strdup_printf(
        "x11:%lx", static_cast<unsigned long>(GDK_WINDOW_XID(window)));
      parent.Assign(handle);
      g_free(handle);
    }
#endif
    mPortalParentDestroy =
      g_signal_connect(mPortalParent,
                       "destroy",
                       G_CALLBACK(+[](GtkWidget*, gpointer data) {
                         auto picker = static_cast<nsFilePicker*>(data);
                         if (picker->mPortal)
                           picker->mPortal->Cancel();
                       }),
                       this);
  }
  mRunning = true;
  mCallback = callback;
  NS_ADDREF_THIS();
  mPortal = PortalFileChooser::Open(
    parent.get(),
    NS_ConvertUTF16toUTF8(mTitle).get(),
    mMode == modeSave,
    mMode == modeGetFolder,
    g_variant_builder_end(&options),
    [this](PortalFileChooser::Result result, GVariant* values) {
      PortalDone(result, values);
    });
}

void
nsFilePicker::PortalDone(PortalFileChooser::Result status, GVariant* values)
{
  if (mPortalParent) {
    g_signal_handler_disconnect(mPortalParent, mPortalParentDestroy);
    g_object_unref(mPortalParent);
    mPortalParent = nullptr;
    mPortalParentDestroy = 0;
  }
  mPortal.reset();
  mRunning = false;
  nsCOMPtr<nsIFilePickerShownCallback> callback;
  callback.swap(mCallback);
  if (status == PortalFileChooser::Result::Unavailable) {
    nsresult rv = OpenGtk(callback);
    if (NS_FAILED(rv)) {
      mResult = returnCancel;
      if (callback)
        callback->Done(returnCancel);
    }
    NS_RELEASE_THIS();
    return;
  }

  int16_t result = returnCancel;
  if (status == PortalFileChooser::Result::Accepted && values) {
    GVariant* uris =
      g_variant_lookup_value(values, "uris", G_VARIANT_TYPE_STRING_ARRAY);
    if (uris) {
      gsize count;
      const gchar** list = g_variant_get_strv(uris, &count);
      bool valid = count > 0 && (mMode == modeOpenMultiple || count == 1);
      for (gsize i = 0; valid && i < count; ++i) {
        nsCOMPtr<nsIURI> uri;
        nsCOMPtr<nsIFile> file;
        nsresult rv = NS_NewURI(getter_AddRefs(uri), list[i]);
        nsCOMPtr<nsIFileURL> fileURL = do_QueryInterface(uri);
        valid = NS_SUCCEEDED(rv) && fileURL &&
                NS_SUCCEEDED(fileURL->GetFile(getter_AddRefs(file)));
        if (valid)
          mFiles.AppendObject(file);
      }
      if (valid) {
        mFileURL.Assign(list[0]);
        result = returnOK;
        if (mMode == modeSave) {
          bool exists = false;
          mFiles[0]->Exists(&exists);
          if (exists)
            result = returnReplace;
        }
        nsCOMPtr<nsIFile> dir;
        mFiles[0]->GetParent(getter_AddRefs(dir));
        if (dir)
          dir.swap(mPrevDisplayDirectory);
      } else {
        mFiles.Clear();
        mFileURL.Truncate();
      }
      g_free(list);
      g_variant_unref(uris);
    }
    GVariant* filter = g_variant_lookup_value(
      values, "current_filter", G_VARIANT_TYPE("(sa(us))"));
    if (filter) {
      for (uint32_t i = 0; i < mFilters.Length(); ++i) {
        GVariant* expected = g_variant_ref_sink(PortalFilter(i));
        bool equal = g_variant_equal(filter, expected);
        g_variant_unref(expected);
        if (equal) {
          mSelectedType = i;
          break;
        }
      }
      g_variant_unref(filter);
    }
  }
  mResult = result;
  if (callback)
    callback->Done(result);
  NS_RELEASE_THIS();
}
