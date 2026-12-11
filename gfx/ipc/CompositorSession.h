/* -*- Mode: C++; tab-width: 8; indent-tabs-mode: nil; c-basic-offset: 4 -*- */
/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */
#ifndef _include_mozilla_gfx_ipc_CompositorSession_h_
#define _include_mozilla_gfx_ipc_CompositorSession_h_

#include "base/basictypes.h"
#include "Layers.h"
#include "mozilla/gfx/Point.h"
#include "mozilla/layers/LayersTypes.h"
#include "mozilla/layers/CompositorTypes.h"
#include "nsISupportsImpl.h"
#include "Units.h"

class nsIWidget;

namespace mozilla {
namespace widget {
class CompositorWidget;
class CompositorWidgetDelegate;
} // namespace widget
namespace layers {

class GeckoContentController;
class IAPZCTreeManager;
class CompositorBridgeParent;
class CompositorBridgeChild;

class CompositorSession final
{

  typedef widget::CompositorWidget CompositorWidget;
  typedef widget::CompositorWidgetDelegate CompositorWidgetDelegate;

public:
  NS_INLINE_DECL_THREADSAFE_REFCOUNTING(CompositorSession)

  static RefPtr<CompositorSession> Create(
    nsIWidget* aWidget,
    LayerManager* aLayerManager,
    const uint64_t& aRootLayerTreeId,
    CSSToLayoutDeviceScale aScale,
    bool aUseAPZ,
    bool aUseExternalSurfaceSize,
    const gfx::IntSize& aSurfaceSize);

  bool Reset(const nsTArray<LayersBackend>& aBackendHints,
             TextureFactoryIdentifier* aOutIdentifier);

  void Shutdown();

  // This returns the in-process CompositorBridgeParent.
  CompositorBridgeParent* GetInProcessBridge() const;

  // Set the GeckoContentController for the root of the layer tree.
  void SetContentController(GeckoContentController* aController);

  // Return the Async Pan/Zoom Tree Manager for this compositor.
  RefPtr<IAPZCTreeManager> GetAPZCTreeManager() const;

  // Return the child end of the compositor IPC bridge.
  CompositorBridgeChild* GetCompositorBridgeChild();

  // Return the proxy for accessing the compositor's widget.
  CompositorWidgetDelegate* GetCompositorWidgetDelegate() {
    return mCompositorWidgetDelegate;
  }

  // Return the id of the root layer tree.
  uint64_t RootLayerTreeId() const {
    return mRootLayerTreeId;
  }

private:
  CompositorSession(widget::CompositorWidget* aWidget,
                    CompositorBridgeChild* aChild,
                    CompositorBridgeParent* aParent);
  ~CompositorSession();

  CompositorWidgetDelegate* mCompositorWidgetDelegate;
  RefPtr<CompositorBridgeChild> mCompositorBridgeChild;
  RefPtr<CompositorBridgeParent> mCompositorBridgeParent;
  RefPtr<CompositorWidget> mCompositorWidget;
  uint64_t mRootLayerTreeId;

  DISALLOW_COPY_AND_ASSIGN(CompositorSession);
};

} // namespace layers
} // namespace mozilla

#endif // _include_mozilla_gfx_ipc_CompositorSession_h_
