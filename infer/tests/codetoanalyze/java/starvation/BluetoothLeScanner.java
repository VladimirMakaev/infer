/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package android.bluetooth.le;

// This suite compiles its own class under the platform name, so the platform's model of its scan
// calls must not apply: its methods, and its abstract and native declarations, are this suite's
// own (see AScannerCallerFirst.java and CapturedPlatformName.java).
public abstract class BluetoothLeScanner {
  int mStops;

  public synchronized void stopScan(ScanCallback callback) {
    mStops++;
  }

  public abstract void startScan(ScanCallback callback);

  public native void flushPendingScanResults(ScanCallback callback);
}
