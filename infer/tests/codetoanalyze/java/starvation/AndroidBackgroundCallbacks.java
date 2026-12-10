/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

import android.app.Activity;
import android.app.Instrumentation;
import android.app.Service;
import android.content.Intent;
import android.media.MediaScannerConnection;
import android.net.ConnectivityManager;
import android.net.Network;
import android.net.Uri;
import android.os.Binder;
import android.os.Bundle;
import android.os.Handler;
import android.os.IBinder;
import android.os.IInterface;
import android.os.Looper;
import android.os.Parcel;
import android.os.RemoteException;
import android.service.euicc.EuiccService;
import android.support.annotation.UiThread;
import android.support.annotation.WorkerThread;
import android.view.View;
import androidx.example.ScanEvents;
import java.util.concurrent.Future;

class AndroidBackgroundCallbacks {
  static void block(Future<?> work) {
    try {
      work.get();
    } catch (Exception e) {
    }
  }

  // The framework delivers scan completion on a background thread.
  static class ScanCompletionOk implements MediaScannerConnection.OnScanCompletedListener {
    Future<?> work;

    @Override
    public void onScanCompleted(String path, Uri uri) {
      block(work);
    }
  }

  // The client interface redeclares onScanCompleted; it is delivered the same way.
  static class ScanClientOk implements MediaScannerConnection.MediaScannerConnectionClient {
    Future<?> work;

    @Override
    public void onMediaScannerConnected() {}

    @Override
    public void onScanCompleted(String path, Uri uri) {
      block(work);
    }
  }

  // Matching another android* declaration, which promises no thread, changes nothing.
  static class WorkerOnlyScanOk
      implements MediaScannerConnection.OnScanCompletedListener, ScanEvents {
    Future<?> work;

    @Override
    public void onScanCompleted(String path, Uri uri) {
      block(work);
    }
  }

  // Instrumentation starts on its own thread, unlike Activity.onStart.
  static class InstrumentationStartOk extends Instrumentation {
    Future<?> work;

    @Override
    public void onStart() {
      block(work);
    }
  }

  static class ExplicitUiScanBad implements MediaScannerConnection.OnScanCompletedListener {
    Future<?> work;

    @Override
    @UiThread
    public void onScanCompleted(String path, Uri uri) {
      block(work);
    }
  }

  static class ExplicitUiInstrumentationBad extends Instrumentation {
    Future<?> work;

    @Override
    @UiThread
    public void onStart() {
      block(work);
    }
  }

  static class ExplicitWorkerOk extends Instrumentation {
    Future<?> work;

    @Override
    @WorkerThread
    public void onStart() {
      block(work);
    }
  }

  // The IEuiccService wrapper of an EuiccService runs these callbacks on the service's executor.
  static class EuiccCallbackOk extends EuiccService {
    Future<?> work;

    @Override
    public int onDeleteSubscription(int slotId, String iccid) {
      block(work);
      return 0;
    }
  }

  // ... but its Service lifecycle still runs on the main thread.
  static class EuiccLifecycleBad extends EuiccService {
    Future<?> work;

    @Override
    public void onCreate() {
      block(work);
    }

    @Override
    public int onDeleteSubscription(int slotId, String iccid) {
      return 0;
    }
  }

  // Binder transactions keep the main-thread inference: in this process Binder.transact runs
  // onTransact on the caller, whatever type the reference has, and an interface call runs the
  // implementation inline; whether an instance is published to other processes is not tracked.
  interface IPing extends IInterface {
    void ping();
  }

  abstract static class PingStub extends Binder implements IPing {
    @Override
    public IBinder asBinder() {
      return this;
    }

    @Override
    public void ping() {}
  }

  static class BinderFieldBad extends Activity {
    static class Stub extends PingStub {
      Future<?> work;

      @Override
      protected boolean onTransact(int code, Parcel data, Parcel reply, int flags) {
        block(work);
        return true;
      }
    }

    private final Binder local = new Stub();

    @Override
    public void onCreate(Bundle state) {
      try {
        local.transact(IBinder.FIRST_CALL_TRANSACTION, null, null, IBinder.FLAG_ONEWAY);
      } catch (RemoteException e) {
      }
    }
  }

  static class IBinderFieldBad extends Activity {
    static class Stub extends PingStub {
      Future<?> work;

      @Override
      protected boolean onTransact(int code, Parcel data, Parcel reply, int flags) {
        block(work);
        return true;
      }
    }

    private final IBinder local = new Stub();

    @Override
    public void onCreate(Bundle state) {
      try {
        local.transact(IBinder.FIRST_CALL_TRANSACTION, null, null, IBinder.FLAG_ONEWAY);
      } catch (RemoteException e) {
      }
    }
  }

  static class InterfaceCallBad extends Activity {
    static class Stub extends PingStub {
      Future<?> work;

      @Override
      public void ping() {
        onTransact(0, null, null, 0);
      }

      @Override
      protected boolean onTransact(int code, Parcel data, Parcel reply, int flags) {
        block(work);
        return true;
      }
    }

    private final IPing local = new Stub();

    @Override
    public void onCreate(Bundle state) {
      local.ping();
    }
  }

  // A stub that never leaves the process: its transaction runs on the main looper, as does the
  // click on its attached view, so the main-thread block is reported and the two lock orders
  // never overlap (no deadlock).
  static class MainLooperStub extends Activity {
    static class Listener extends PingStub implements View.OnClickListener {
      Future<?> work;
      final Object a = new Object();
      final Object b = new Object();

      @Override
      protected boolean onTransact(int code, Parcel data, Parcel reply, int flags) {
        synchronized (a) {
          synchronized (b) {
            block(work);
            return true;
          }
        }
      }

      @Override
      public void onClick(View view) {
        synchronized (b) {
          synchronized (a) {
          }
        }
      }
    }

    private final Listener local = new Listener();

    @Override
    public void onCreate(Bundle state) {
      View target = new View(this);
      target.setOnClickListener(local);
      setContentView(target);
      new Handler(Looper.getMainLooper())
          .post(
              new Runnable() {
                @Override
                public void run() {
                  local.onTransact(0, null, null, 0);
                }
              });
    }
  }

  // An unrelated transact overload calls nothing.
  static class OverloadOk extends Activity {
    static class Overloaded extends Binder {
      Future<?> work;

      public boolean transact(int code) {
        return true;
      }

      protected boolean onTransact(int code) {
        block(work);
        return true;
      }
    }

    private final Overloaded local = new Overloaded();

    @Override
    public void onCreate(Bundle state) {
      local.transact(1);
    }
  }

  // Published by onBind, the transactions run on the binder thread pool.
  static class FP_PublishedBinderService extends Service {
    static class Stub extends PingStub {
      Future<?> work;

      @Override
      protected boolean onTransact(int code, Parcel data, Parcel reply, int flags) {
        block(work);
        return true;
      }
    }

    private final Stub binder = new Stub();

    @Override
    public IBinder onBind(Intent intent) {
      return binder;
    }
  }

  // A NetworkCallback runs on the Handler it is registered with: a main-looper Handler here.
  static class NetworkCallbackOnMainHandlerBad extends ConnectivityManager.NetworkCallback {
    Future<?> work;

    @Override
    public void onAvailable(Network network) {
      block(work);
    }
  }

  // Registered without a Handler, the callback runs on ConnectivityThread. The thread depends on
  // the registration, which the analysis of the callback does not see.
  static class FP_NetworkCallbackWithoutHandler extends ConnectivityManager.NetworkCallback {
    Future<?> work;

    @Override
    public void onAvailable(Network network) {
      block(work);
    }
  }

  // A direct call runs on the caller's thread, independently of framework dispatch.
  static class MainCallerBad {
    ScanCompletionOk scanner;
    InstrumentationStartOk instrumentation;
    EuiccCallbackOk euicc;

    @UiThread
    public void scanBad() {
      scanner.onScanCompleted("", null);
    }

    @UiThread
    public void instrumentationBad() {
      instrumentation.onStart();
    }

    @UiThread
    public void euiccBad() {
      euicc.onDeleteSubscription(0, "");
    }
  }

  static class ActivityControlBad extends Activity {
    Future<?> work;

    @Override
    public void onCreate(Bundle state) {
      block(work);
    }
  }
}
