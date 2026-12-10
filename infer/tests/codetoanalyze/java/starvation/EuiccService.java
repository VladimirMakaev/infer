/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// Minimal stand-in for android.service.euicc.EuiccService, which is not on the test classpath.
// The framework runs every IEuiccService call on the service's own executor; only the Service
// lifecycle runs on the main thread.
package android.service.euicc;

import android.app.Service;
import android.content.Intent;
import android.os.IBinder;

public abstract class EuiccService extends Service {
  @Override
  public void onCreate() {}

  @Override
  public IBinder onBind(Intent intent) {
    return null;
  }

  public abstract int onDeleteSubscription(int slotId, String iccid);
}
