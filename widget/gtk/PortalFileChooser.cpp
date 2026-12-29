/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */
#include "PortalFileChooser.h"
#include <utility>

static const char kService[] = "org.freedesktop.portal.Desktop";
static const char kPath[] = "/org/freedesktop/portal/desktop";
static const char kChooser[] = "org.freedesktop.portal.FileChooser";
static const char kRequest[] = "org.freedesktop.portal.Request";

PortalFileChooser::PortalFileChooser(const char* parent,
                                     const char* title,
                                     bool save,
                                     bool directory,
                                     GVariant* options,
                                     Callback cb)
  : mParent(parent)
  , mTitle(title)
  , mSave(save)
  , mDirectory(directory)
  , mOptions(g_variant_ref_sink(options))
  , mCallback(std::move(cb))
  , mCancel(g_cancellable_new())
{
}

std::shared_ptr<PortalFileChooser>
PortalFileChooser::Open(const char* parent,
                        const char* title,
                        bool save,
                        bool directory,
                        GVariant* options,
                        Callback cb)
{
  auto request = Pending(new PortalFileChooser(
    parent, title, save, directory, options, std::move(cb)));
  g_bus_get(
    G_BUS_TYPE_SESSION, request->mCancel, BusReady, new Pending(request));
  return request;
}

PortalFileChooser::~PortalFileChooser()
{
  if (mBus) {
    if (mResponse)
      g_dbus_connection_signal_unsubscribe(mBus, mResponse);
    if (mOwner)
      g_dbus_connection_signal_unsubscribe(mBus, mOwner);
    if (mClosed)
      g_signal_handler_disconnect(mBus, mClosed);
    g_object_unref(mBus);
  }
  g_object_unref(mCancel);
  g_variant_unref(mOptions);
}

void
PortalFileChooser::Finish(Result result, GVariant* values)
{
  if (mDone)
    return;
  auto keepAlive = shared_from_this();
  mDone = true;
  g_cancellable_cancel(mCancel);
  if (mResponse) {
    g_dbus_connection_signal_unsubscribe(mBus, mResponse);
    mResponse = 0;
  }
  if (mOwner) {
    g_dbus_connection_signal_unsubscribe(mBus, mOwner);
    mOwner = 0;
  }
  if (mClosed) {
    g_signal_handler_disconnect(mBus, mClosed);
    mClosed = 0;
  }
  auto callback = std::move(mCallback);
  callback(result, values);
}

void
PortalFileChooser::CloseRequest()
{
  if (mBus && !mPath.empty()) {
    g_dbus_connection_call(mBus,
                           kService,
                           mPath.c_str(),
                           kRequest,
                           "Close",
                           nullptr,
                           nullptr,
                           G_DBUS_CALL_FLAGS_NONE,
                           5000,
                           nullptr,
                           nullptr,
                           nullptr);
  }
}

void
PortalFileChooser::Cancel()
{
  if (mDone)
    return;
  CloseRequest();
  Finish(Result::Cancelled);
}

void
PortalFileChooser::BusReady(GObject*, GAsyncResult* result, gpointer data)
{
  std::unique_ptr<Pending> pending(static_cast<Pending*>(data));
  auto self = *pending;
  GError* error = nullptr;
  auto bus = g_bus_get_finish(result, &error);
  if (error)
    g_error_free(error);
  if (self->mDone) {
    if (bus)
      g_object_unref(bus);
    return;
  }
  if (!bus) {
    self->Finish(Result::Unavailable);
    return;
  }
  self->mBus = bus;
  // Losing a desktop service must not terminate the browser process.
  g_dbus_connection_set_exit_on_close(bus, FALSE);
  self->mClosed =
    g_signal_connect(bus, "closed", G_CALLBACK(Closed), self.get());
  self->mOwner = g_dbus_connection_signal_subscribe(bus,
                                                    "org.freedesktop.DBus",
                                                    "org.freedesktop.DBus",
                                                    "NameOwnerChanged",
                                                    "/org/freedesktop/DBus",
                                                    kService,
                                                    G_DBUS_SIGNAL_FLAGS_NONE,
                                                    OwnerChanged,
                                                    self.get(),
                                                    nullptr);
  // Check support before showing anything. Folder selection requires v3.
  g_dbus_connection_call(bus,
                         kService,
                         kPath,
                         "org.freedesktop.DBus.Properties",
                         "Get",
                         g_variant_new("(ss)", kChooser, "version"),
                         G_VARIANT_TYPE("(v)"),
                         G_DBUS_CALL_FLAGS_NONE,
                         10000,
                         self->mCancel,
                         VersionReady,
                         new Pending(self));
}

void
PortalFileChooser::VersionReady(GObject* source,
                                GAsyncResult* result,
                                gpointer data)
{
  std::unique_ptr<Pending> pending(static_cast<Pending*>(data));
  auto self = *pending;
  GError* error = nullptr;
  auto reply =
    g_dbus_connection_call_finish(G_DBUS_CONNECTION(source), result, &error);
  guint32 version = 0;
  if (reply) {
    GVariant* value;
    g_variant_get(reply, "(v)", &value);
    if (g_variant_is_of_type(value, G_VARIANT_TYPE_UINT32))
      version = g_variant_get_uint32(value);
    g_variant_unref(value);
    g_variant_unref(reply);
  }
  if (error)
    g_error_free(error);
  if (self->mDone)
    return;
  if (!version || (self->mDirectory && version < 3)) {
    self->Finish(Result::Unavailable);
    return;
  }
  self->Request();
}

void
PortalFileChooser::Subscribe()
{
  if (mResponse)
    g_dbus_connection_signal_unsubscribe(mBus, mResponse);
  mResponse = g_dbus_connection_signal_subscribe(mBus,
                                                 kService,
                                                 kRequest,
                                                 "Response",
                                                 mPath.c_str(),
                                                 nullptr,
                                                 G_DBUS_SIGNAL_FLAGS_NONE,
                                                 Response,
                                                 this,
                                                 nullptr);
}

void
PortalFileChooser::Request()
{
  static guint serial = 0;
  gchar* token = g_strdup_printf("basilisk_%u", ++serial);
  gchar* sender = g_strdup(g_dbus_connection_get_unique_name(mBus) + 1);
  g_strdelimit(sender, ".", '_');
  mPath = std::string("/org/freedesktop/portal/desktop/request/") + sender +
          "/" + token;
  g_free(sender);
  // Subscribe before calling OpenFile: a response can precede its method reply.
  Subscribe();
  GVariantBuilder options;
  g_variant_builder_init(&options, G_VARIANT_TYPE_VARDICT);
  GVariantIter iter;
  g_variant_iter_init(&iter, mOptions);
  const char* key;
  GVariant* value;
  while (g_variant_iter_next(&iter, "{&sv}", &key, &value)) {
    g_variant_builder_add(&options, "{sv}", key, value);
    g_variant_unref(value);
  }
  g_variant_builder_add(
    &options, "{sv}", "handle_token", g_variant_new_string(token));
  g_free(token);
  g_dbus_connection_call(mBus,
                         kService,
                         kPath,
                         kChooser,
                         mSave ? "SaveFile" : "OpenFile",
                         g_variant_new("(ss@a{sv})",
                                       mParent.c_str(),
                                       mTitle.c_str(),
                                       g_variant_builder_end(&options)),
                         G_VARIANT_TYPE("(o)"),
                         G_DBUS_CALL_FLAGS_NONE,
                         10000,
                         mCancel,
                         CallReady,
                         new Pending(shared_from_this()));
}

void
PortalFileChooser::CallReady(GObject* source,
                             GAsyncResult* result,
                             gpointer data)
{
  std::unique_ptr<Pending> pending(static_cast<Pending*>(data));
  auto self = *pending;
  GError* error = nullptr;
  auto reply =
    g_dbus_connection_call_finish(G_DBUS_CONNECTION(source), result, &error);
  if (!self->mDone) {
    if (!reply) {
      // A timed-out method may already have created a dialog. Close the
      // predicted request before allowing a native fallback.
      self->CloseRequest();
      self->Finish(Result::Unavailable);
    } else {
      const char* path;
      g_variant_get(reply, "(&o)", &path);
      if (self->mPath != path) {
        self->mPath = path;
        self->Subscribe(); // Compatibility with older portal implementations.
      }
    }
  }
  if (reply)
    g_variant_unref(reply);
  if (error)
    g_error_free(error);
}

void
PortalFileChooser::Response(GDBusConnection*,
                            const gchar*,
                            const gchar*,
                            const gchar*,
                            const gchar*,
                            GVariant* parameters,
                            gpointer data)
{
  auto self = static_cast<PortalFileChooser*>(data)->shared_from_this();
  if (!g_variant_is_of_type(parameters, G_VARIANT_TYPE("(ua{sv})"))) {
    self->Finish(Result::Cancelled);
    return;
  }
  guint response;
  GVariant* values;
  g_variant_get(parameters, "(u@a{sv})", &response, &values);
  // Cancellation and portal-reported failures must not open a second dialog.
  self->Finish(response == 0 ? Result::Accepted : Result::Cancelled, values);
  g_variant_unref(values);
}

void
PortalFileChooser::OwnerChanged(GDBusConnection*,
                                const gchar*,
                                const gchar*,
                                const gchar*,
                                const gchar*,
                                GVariant* parameters,
                                gpointer data)
{
  const char *name, *oldOwner, *newOwner;
  g_variant_get(parameters, "(&s&s&s)", &name, &oldOwner, &newOwner);
  if (*oldOwner)
    static_cast<PortalFileChooser*>(data)->Finish(Result::Cancelled);
}

void
PortalFileChooser::Closed(GDBusConnection*, gboolean, GError*, gpointer data)
{
  static_cast<PortalFileChooser*>(data)->Finish(Result::Cancelled);
}
