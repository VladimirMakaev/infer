/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.content.Context;
import android.media.AudioManager;
import android.net.ConnectivityManager;
import android.net.wifi.WifiManager;
import android.os.Binder;
import android.os.RemoteException;
import android.support.annotation.UiThread;

class Binders {
  Binder b;

  void doTransact() throws RemoteException {
    b.transact(0, null, null, 0);
  }

  void doOneWayTransact() throws RemoteException {
    b.transact(0, null, null, 1);
  }

  // assert happens after bad call so thread status is still unknown
  void FN_interBad() throws RemoteException {
    b.transact(0, null, null, 0);
    forceMainThread();
  }

  void interBad() throws RemoteException {
    forceMainThread();
    b.transact(0, null, null, 0);
  }

  void intraBad() throws RemoteException {
    OurThreadUtils.assertMainThread();
    doTransact();
  }

  @UiThread
  void annotationBad() throws RemoteException {
    doTransact();
  }

  void intraOk() throws RemoteException {
    b.transact(0, null, null, 0);
  }

  void interOk() throws RemoteException {
    doTransact();
  }

  void oneWayOk() throws RemoteException {
    OurThreadUtils.assertMainThread();
    doOneWayTransact();
  }

  void forceMainThread() {
    OurThreadUtils.assertMainThread();
  }

  @UiThread
  void getActiveNetworkInfoBad(ConnectivityManager c) {
    c.getActiveNetworkInfo();
  }

  @UiThread
  int doGetStreamVolumeBad(AudioManager a) {
    return a.getStreamVolume(0);
  }

  @UiThread
  int doGetRingerModeBad(AudioManager a) {
    return a.getRingerMode();
  }

  @UiThread
  int doCheckPermissionOk(Context c) {
    return c.checkPermission("", 0, 0); // local on an Android 11+ cache hit (see the note below)
  }

  @UiThread
  int doCheckSelfPermissionOk(Context c) {
    return c.checkSelfPermission(""); // local on an Android 11+ cache hit (see the note below)
  }

  @UiThread
  void doGetConnectionInfoBad(WifiManager w) {
    w.getConnectionInfo();
  }

  @UiThread
  int doCheckSelfPermissionOnActivityOk(android.app.Activity a) {
    return a.checkSelfPermission("");
  }

  Object permissionLock;

  void checkSelfPermissionUnderLock(Context c) {
    synchronized (permissionLock) {
      c.checkSelfPermission("");
    }
  }

  // no STARVATION reported, though a cache miss or bypass makes the check under the lock an IPC
  @UiThread
  void takePermissionLockOnUiThreadOk() {
    synchronized (permissionLock) {
    }
  }

  Object wifiLock;

  void getConnectionInfoUnderLock(WifiManager w) {
    synchronized (wifiLock) {
      w.getConnectionInfo();
    }
  }

  @UiThread
  void takeWifiLockOnUiThreadBad() {
    synchronized (wifiLock) {
    }
  }

  // Note: only calls to the framework's own checkPermission(String,int,int) and
  // checkSelfPermission(String) are not modelled as IPC: Android 11+ answers them from a
  // PropertyInvalidatedCache, locally on a hit for the default device. A cache miss or bypass,
  // ordinary checks on Android 10 and earlier, and on Android 15+ a CAMERA or RECORD_AUDIO check
  // from a virtual device's context (VirtualDeviceManager.getVirtualDevice) still reach binder.
  // Other methods of a Context with these names, whose code may not be visible, are still
  // modelled as IPC.
  @UiThread
  int doCheckAppPermissionBad(AppPermissionContext c) {
    return c.checkPermission("");
  }

  @UiThread
  int doCheckPermissionWithTokenBad(AppPermissionContext c) {
    return c.checkPermission("", 0, 0, null);
  }

  // An app's override of the framework signatures is still modelled as IPC, so the binder calls
  // it makes are reported even where Infer cannot see them (here behind an interface).
  @UiThread
  int doCheckSelfPermissionOverrideBad(BinderPermissionContext c) {
    return c.checkSelfPermission("");
  }

  @UiThread
  int doCheckPermissionOverrideBad(BinderPermissionContext c) {
    return c.checkPermission("", 0, 0);
  }

  Object overrideLock;

  void checkSelfPermissionOverrideUnderLock(BinderPermissionContext c) {
    synchronized (overrideLock) {
      c.checkSelfPermission("");
    }
  }

  @UiThread
  void takeOverrideLockOnUiThreadBad() {
    synchronized (overrideLock) {
    }
  }
}

// stands for a binder proxy whose code Infer does not see
interface PermissionService {
  int check(String permission);
}

class BinderPermissionContext extends android.content.ContextWrapper {
  PermissionService service;

  BinderPermissionContext(Context base) {
    super(base);
  }

  @Override
  public int checkSelfPermission(String permission) {
    return service.check(permission);
  }

  @Override
  public int checkPermission(String permission, int pid, int uid) {
    return service.check(permission);
  }
}

abstract class AppPermissionContext extends android.content.ContextWrapper {
  AppPermissionContext(Context base) {
    super(base);
  }

  abstract int checkPermission(String permission);

  abstract int checkPermission(String permission, int pid, int uid, android.os.IBinder token);
}
