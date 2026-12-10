/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.bluetooth.le.BluetoothLeScanner;
import android.bluetooth.le.ScanCallback;
import android.support.annotation.UiThread;

// Captured before BluetoothLeScanner.java, so the scanner class is first met as a callee here. Its
// stopScan is still this suite's own method, analysed as written.
class AScannerCallerFirst {
  BluetoothLeScanner mScanner;
  ScanCallback mCallback;
  final Object mLock = new Object();

  @UiThread
  void stopCapturedScannerOnUiThreadOk() {
    mScanner.stopScan(mCallback);
  }

  // the captured stopScan locks the scanner, so this takes mLock and then the scanner...
  void stopScanUnderLockBad() {
    synchronized (mLock) {
      mScanner.stopScan(mCallback);
    }
  }

  // ...and this takes them in the reverse order
  void scannerThenLockBad() {
    synchronized (mScanner) {
      synchronized (mLock) {
      }
    }
  }
}
