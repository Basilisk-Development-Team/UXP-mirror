/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */
#ifndef PortalFileChooser_h
#define PortalFileChooser_h

#include <gio/gio.h>
#include <functional>
#include <memory>
#include <string>

// An asynchronous FileChooser request. No GTK dependency: the desktop portal
// owns the dialog. All methods and callbacks run on the default main context.
class PortalFileChooser : public std::enable_shared_from_this<PortalFileChooser>
{
public:
  enum class Result
  {
    Accepted,
    Cancelled,
    Unavailable
  };
  using Callback = std::function<void(Result, GVariant*)>;
  static std::shared_ptr<PortalFileChooser> Open(const char* parent,
                                                 const char* title,
                                                 bool save,
                                                 bool directory,
                                                 GVariant* options,
                                                 Callback cb);
  ~PortalFileChooser();
  void Cancel();

private:
  PortalFileChooser(const char*, const char*, bool, bool, GVariant*, Callback);
  void Finish(Result, GVariant* = nullptr);
  void Request();
  void CloseRequest();
  void Subscribe();
  static void BusReady(GObject*, GAsyncResult*, gpointer);
  static void VersionReady(GObject*, GAsyncResult*, gpointer);
  static void CallReady(GObject*, GAsyncResult*, gpointer);
  static void Response(GDBusConnection*,
                       const gchar*,
                       const gchar*,
                       const gchar*,
                       const gchar*,
                       GVariant*,
                       gpointer);
  static void OwnerChanged(GDBusConnection*,
                           const gchar*,
                           const gchar*,
                           const gchar*,
                           const gchar*,
                           GVariant*,
                           gpointer);
  static void Closed(GDBusConnection*, gboolean, GError*, gpointer);
  using Pending = std::shared_ptr<PortalFileChooser>;
  std::string mParent, mTitle, mPath;
  bool mSave, mDirectory, mDone = false;
  GVariant* mOptions;
  Callback mCallback;
  GDBusConnection* mBus = nullptr;
  GCancellable* mCancel;
  guint mResponse = 0, mOwner = 0;
  gulong mClosed = 0;
};
#endif
