/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.bluetooth.BluetoothAdapter;
import android.bluetooth.le.BluetoothLeScanner;
import android.bluetooth.le.ScanCallback;
import android.bluetooth.le.ScanFilter;
import android.bluetooth.le.ScanSettings;
import android.os.IBinder;
import android.os.RemoteException;
import android.support.annotation.UiThread;
import android.support.annotation.WorkerThread;
import java.util.List;

// BluetoothLeScanner comes from the platform jar here, so its scan calls are modelled as waiting
// for the Bluetooth process. This suite deduplicates reports, as a default run does.
class PlatformBinderWrappers {
  BluetoothAdapter mAdapter;
  BluetoothLeScanner mScanner;
  ScanCallback mCallback;
  List<ScanFilter> mFilters;
  ScanSettings mSettings;
  IBinder mBinder;
  final Object mScanLock = new Object();
  final Object mSendLock = new Object();

  private void scanAndSend() throws RemoteException {
    mScanner.stopScan(mCallback);
    send();
  }

  private void send() throws RemoteException {
    mBinder.transact(1, null, null, 0);
  }

  // Two independent waits reached through one call, so their reports share a location: the
  // transaction keeps the report it gets without the model, and the scan gets one of its own.
  @UiThread
  void scanAndSendOnUiThreadBad() throws RemoteException {
    scanAndSend();
  }

  void scanAndSendUnderLock() throws RemoteException {
    synchronized (mSendLock) {
      scanAndSend();
    }
  }

  // the same for another thread holding the lock across both waits
  @UiThread
  void lockHeldAcrossScanAndSendBad() {
    synchronized (mSendLock) {
      mCallback = null;
    }
  }

  @UiThread
  void stopScanOnUiThreadBad() {
    mScanner.stopScan(mCallback);
  }

  @UiThread
  void startScanOnUiThreadBad() {
    mScanner.startScan(mCallback);
  }

  @UiThread
  void startFilteredScanOnUiThreadBad() {
    mScanner.startScan(mFilters, mSettings, mCallback);
  }

  @UiThread
  void flushScanResultsOnUiThreadBad() {
    mScanner.flushPendingScanResults(mCallback);
  }

  // the platform answers these from a process-local cache in the common case
  @UiThread
  void getScannerOnUiThreadOk() {
    mScanner = mAdapter.getBluetoothLeScanner();
  }

  @UiThread
  boolean isEnabledOnUiThreadOk() {
    return mAdapter.isEnabled();
  }

  @WorkerThread
  void stopScanOnWorkerThreadOk() {
    mScanner.stopScan(mCallback);
  }

  void stopScanUnderLock() {
    synchronized (mScanLock) {
      mScanner.stopScan(mCallback);
    }
  }

  // another thread may hold mScanLock while it waits for the Bluetooth process
  @UiThread
  void lockHeldAcrossStopScanBad() {
    synchronized (mScanLock) {
      mCallback = null;
    }
  }

  // a class of the same simple name from the analysed sources is analysed as written
  static class LocalScanner {
    static class BluetoothLeScanner {
      void stopScan(ScanCallback callback) {}
    }
  }

  @UiThread
  void stopLocalScannerOnUiThreadOk(LocalScanner.BluetoothLeScanner scanner) {
    scanner.stopScan(mCallback);
  }
}
