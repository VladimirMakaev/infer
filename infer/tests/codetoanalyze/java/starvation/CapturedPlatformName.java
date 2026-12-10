/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.bluetooth.le.BluetoothLeScanner;
import android.bluetooth.le.ScanCallback;
import android.os.IBinder;
import android.os.RemoteException;
import android.support.annotation.UiThread;

class CapturedPlatformName {
  BluetoothLeScanner mScanner;
  ScanCallback mCallback;
  IBinder mBinder;

  // BluetoothLeScanner is compiled from this suite's sources, not taken from the platform
  @UiThread
  void stopCapturedScannerOnUiThreadOk() {
    mScanner.stopScan(mCallback);
  }

  // only declared here, abstract: the call has no body, but it is not the platform's method
  @UiThread
  void startCapturedScanOnUiThreadOk() {
    mScanner.startScan(mCallback);
  }

  // only declared here, native: likewise
  @UiThread
  void flushCapturedScanOnUiThreadOk() {
    mScanner.flushPendingScanResults(mCallback);
  }

  @UiThread
  void transactOnUiThreadBad() throws RemoteException {
    mBinder.transact(1, null, null, 0);
  }
}
