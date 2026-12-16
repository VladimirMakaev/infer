/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import java.io.BufferedInputStream;
import java.io.ByteArrayOutputStream;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.ServerSocket;
import java.net.Socket;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;
import java.util.zip.ZipOutputStream;

class ResourceOwnership {
  static class Worker extends Thread {
    final Socket socket;
    Worker(Socket socket) { this.socket = socket; }
    public void run() {
      try { socket.getInputStream().read(); }
      catch (IOException ignored) {}
      finally { try { socket.close(); } catch (IOException ignored) {} }
    }
  }
  static void acceptedThreadOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new Worker(socket).start();
  }
  static void acceptedLambdaThreadOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new Thread(() -> {
      try { socket.getInputStream().read(); }
      catch (IOException ignored) {}
      finally { try { socket.close(); } catch (IOException ignored) {} }
    }).start();
  }
  static void acceptedFinallyClosedOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    try { socket.getInputStream().read(); }
    finally { socket.close(); }
  }
  static void acceptedAccessorExceptionBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    socket.getInputStream().read();
    socket.close();
  }
  static void constructorAccessorExceptionBad() throws IOException {
    Socket socket = new Socket("localhost", 9876);
    socket.getInputStream().read();
    socket.close();
  }
  static void acceptedUnclosedBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    socket.getInputStream();
  }
  static void callerWrapperFinishedOk(OutputStream caller) throws IOException {
    ZipOutputStream zip = new ZipOutputStream(caller);
    zip.putNextEntry(new ZipEntry("test"));
    zip.closeEntry();
    zip.finish();
  }
  static void ownedUnderlyingFinishedBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    zip.putNextEntry(new ZipEntry("test"));
    zip.closeEntry();
    zip.finish();
  }
  static void zipFinallyClosedOk(InputStream caller) throws IOException {
    ZipInputStream zip = new ZipInputStream(caller);
    try { while (zip.getNextEntry() != null) { zip.read(); } }
    finally { zip.close(); }
  }
  static void zipUnclosedBad(InputStream caller) throws IOException {
    ZipInputStream zip = new ZipInputStream(caller);
    zip.getNextEntry();
  }
  static void closeEveryPathOk(boolean choice) throws IOException {
    FileInputStream input = new FileInputStream("test");
    if (choice) { input.close(); return; }
    input.close();
  }
  static Runnable returnedCaptureOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    return () -> { try { socket.close(); } catch (IOException ignored) {} };
  }
  static void unusedCaptureBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    Runnable unused = () -> { try { socket.close(); } catch (IOException ignored) {} };
  }
  static void unstartedCaptureThreadBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    Thread unused = new Thread(() -> { try { socket.close(); } catch (IOException ignored) {} });
  }
  static void unknownCaptureConsumerOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    consumeCapture(() -> { try { socket.close(); } catch (IOException ignored) {} });
  }
  static native void consumeCapture(Runnable action);
  static void groupThreadOk(ServerSocket server, ThreadGroup group) throws IOException {
    Socket socket = server.accept();
    new Thread(group, () -> { try { socket.close(); } catch (IOException ignored) {} }, "worker", 0).start();
  }
  static void namedThreadOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new Thread(() -> { try { socket.close(); } catch (IOException ignored) {} }, "worker").start();
  }
  static void unstartedButClosedOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    Thread unused = new Thread(() -> { try { socket.close(); } catch (IOException ignored) {} });
    socket.close();
  }
  static void nullThreadBad() { Thread thread = null; thread.start(); }
  static void borrowedZipHelper(OutputStream caller) throws IOException {
    ZipOutputStream zip = new ZipOutputStream(caller);
    zip.putNextEntry(new ZipEntry("test")); zip.closeEntry(); zip.finish();
  }
  static void ownedThroughBorrowedHelperBad() throws IOException {
    FileOutputStream output = new FileOutputStream("test.zip");
    borrowedZipHelper(output);
  }
  static void nestedZipFinallyClosedOk(InputStream input) throws IOException {
    ZipInputStream zip = new ZipInputStream(new BufferedInputStream(input));
    try { while (zip.getNextEntry() != null) { zip.read(); } }
    finally { zip.close(); }
  }
  static class NotStarted extends Thread {
    NotStarted(Runnable action) { super(action); }
    @Override public void start() { }
  }
  static void overriddenStartBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new NotStarted(() -> { try { socket.close(); } catch (IOException ignored) { } }).start();
  }
  static class IgnoresAction extends Thread {
    IgnoresAction(Runnable action) { super(); }
  }
  static void ignoredActionBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new IgnoresAction(() -> { try { socket.close(); } catch (IOException ignored) { } }).start();
  }
  static void nullGroupThreadOk(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new Thread(null, () -> { try { socket.close(); } catch (IOException ignored) { } }).start();
  }
  static void unstartedNullGroupThreadBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    new Thread(null, () -> { try { socket.close(); } catch (IOException ignored) { } });
  }
  static void unstartedNamedThreadBad(ServerSocket server) throws IOException {
    Socket socket = server.accept();
    Thread thread = new Thread(() -> { try { socket.close(); } catch (IOException ignored) { } });
    thread.getName();
  }
  static void freshMemoryZipUnclosedBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new ByteArrayOutputStream());
    zip.putNextEntry(new ZipEntry("test"));
  }
  // close() after finish() still closes the wrapped stream
  static void ownedFinishedThenClosedOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    try {
      zip.putNextEntry(new ZipEntry("test"));
      zip.closeEntry();
      zip.finish();
    } finally {
      zip.close();
    }
  }
  static void ownedFinishedTryWithResourcesOk() throws IOException {
    try (ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"))) {
      zip.putNextEntry(new ZipEntry("test"));
      zip.closeEntry();
      zip.finish();
    }
  }
  static void nestedFinishedThenClosedOk() throws IOException {
    ZipOutputStream zip =
        new ZipOutputStream(new java.io.BufferedOutputStream(new FileOutputStream("test.zip")));
    try {
      zip.putNextEntry(new ZipEntry("test"));
      zip.finish();
    } finally {
      zip.close();
    }
  }
  static void closeQuietly(OutputStream stream) {
    try { stream.close(); } catch (IOException ignored) { }
  }
  static void finishedThenClosedByHelperOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    try {
      zip.putNextEntry(new ZipEntry("test"));
      zip.finish();
    } finally {
      closeQuietly(zip);
    }
  }
  static void deflaterFinishedThenClosedOk() throws IOException {
    java.util.zip.DeflaterOutputStream out =
        new java.util.zip.DeflaterOutputStream(new FileOutputStream("test.z"));
    try {
      out.write(1);
      out.finish();
    } finally {
      out.close();
    }
  }
  static void nestedFinishedOnlyBad() throws IOException {
    ZipOutputStream zip =
        new ZipOutputStream(new java.io.BufferedOutputStream(new FileOutputStream("test.zip")));
    try {
      zip.putNextEntry(new ZipEntry("test"));
    } finally {
      zip.finish();
    }
  }
  static void finishedThenClosedOnlyOnSuccessBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    zip.putNextEntry(new ZipEntry("test"));
    zip.finish();
    zip.close();
  }
  static void ownedZipNeverClosedBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    zip.putNextEntry(new ZipEntry("test"));
    zip.closeEntry();
  }
  // FN: a writer over a borrowed stream is not tracked, so dropping it without finish() or close()
  // loses its buffered entries and its deflater, unreported
  static void FN_borrowedZipAbandonedBad(OutputStream caller) throws IOException {
    ZipOutputStream zip = new ZipOutputStream(caller);
    zip.putNextEntry(new ZipEntry("test"));
  }
  static void finishHelper(ZipOutputStream zip) throws IOException { zip.finish(); }
  // a callee's finish() does not close the wrapped stream either
  static void finishedByHelperBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    finishHelper(zip);
  }
  static void secondFinishInFinallyBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FileOutputStream("test.zip"));
    try {
      zip.finish();
    } finally {
      finishHelper(zip);
    }
  }
  static class FailingCloseOutput extends FileOutputStream {
    FailingCloseOutput(String name) throws IOException { super(name); }
    @Override public void close() throws IOException { throw new IOException("not closed"); }
  }
  // close() of a finished writer throws only from the wrapped stream's close(), which leaves the
  // file open here
  static void finishedThenClosedFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    try {
      zip.finish();
    } finally {
      zip.close();
    }
  }
  static void finishedInsideOuterClosedFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    java.io.BufferedOutputStream outer = new java.io.BufferedOutputStream(zip);
    try {
      zip.finish();
    } finally {
      outer.close();
    }
  }
  static void finishedInsideOuterTryWithResourcesFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    try (java.io.BufferedOutputStream outer = new java.io.BufferedOutputStream(zip)) {
      zip.finish();
    }
  }
  static void finishedOverBufferedFailingDelegateBad() throws IOException {
    ZipOutputStream zip =
        new ZipOutputStream(new java.io.BufferedOutputStream(new FailingCloseOutput("test.zip")));
    try {
      zip.finish();
    } finally {
      zip.close();
    }
  }
  static void closeHelper(OutputStream stream) throws IOException { stream.close(); }
  // the same exception, thrown from a callee's close()
  static void finishedThenClosedByHelperFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    try {
      zip.finish();
    } finally {
      closeHelper(zip);
    }
  }
  // and caught there
  static void finishedThenClosedQuietlyFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    try {
      zip.finish();
    } finally {
      closeQuietly(zip);
    }
  }
  // FN: close() of an unfinished writer can also throw from its own finish(); that exception is
  // taken to release everything, so the failing close() of the wrapped stream is not seen
  static void FN_unfinishedThenClosedFailingDelegateBad() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new FailingCloseOutput("test.zip"));
    try {
      zip.putNextEntry(new ZipEntry("test"));
    } finally {
      zip.close();
    }
  }
  static class SafeCloseOutput extends FileOutputStream {
    SafeCloseOutput(String name) throws IOException { super(name); }
    @Override public void close() throws IOException { super.close(); }
  }
  static class ClosedThenFailingOutput extends FileOutputStream {
    ClosedThenFailingOutput(String name) throws IOException { super(name); }
    @Override public void close() throws IOException {
      super.close();
      throw new IOException("closed anyway");
    }
  }
  static void finishedByHelperThenClosedSafeDelegateOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new SafeCloseOutput("test.zip"));
    try {
      finishHelper(zip);
    } finally {
      zip.close();
    }
  }
  static void finishedAndClosedByHelpersSafeDelegateOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new SafeCloseOutput("test.zip"));
    try {
      finishHelper(zip);
    } finally {
      closeHelper(zip);
    }
  }
  static void finishedSafeDelegateClosedOnCatchOk() throws IOException {
    SafeCloseOutput file = new SafeCloseOutput("test.zip");
    ZipOutputStream zip = new ZipOutputStream(file);
    try {
      finishHelper(zip);
    } finally {
      try {
        closeHelper(zip);
      } catch (IOException e) {
        file.close();
      }
    }
  }
  // the wrapped stream releases its file before its close() throws
  static void finishedThenClosedReleasingDelegateOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new ClosedThenFailingOutput("test.zip"));
    try {
      zip.finish();
    } finally {
      zip.close();
    }
  }
  static class ClosesOut extends java.io.FilterOutputStream {
    ClosesOut(OutputStream out) { super(out); }
    @Override public void close() throws IOException { out.close(); }
  }
  static class FlushFirst extends FileOutputStream {
    FlushFirst(String name) throws IOException { super(name); }
    @Override public void close() throws IOException {
      flush();
      super.close();
    }
  }
  static class Shield extends java.io.FilterOutputStream {
    Shield(OutputStream out) { super(out); }
    @Override public void close() throws IOException { flush(); }
  }
  // a writer finished in a callee is closed with everything it wraps, as before
  static void helperFinishedClosesOutOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new ClosesOut(new FileOutputStream("test.zip")));
    try {
      finishHelper(zip);
    } finally {
      zip.close();
    }
  }
  static void helperFinishedFlushFirstOk() throws IOException {
    try (ZipOutputStream zip = new ZipOutputStream(new FlushFirst("test.zip"))) {
      finishHelper(zip);
    }
  }
  static void helperFinishedOuterClosesOutOk() throws IOException {
    ZipOutputStream zip = new ZipOutputStream(new ClosesOut(new FileOutputStream("test.zip")));
    try (java.io.BufferedOutputStream outer = new java.io.BufferedOutputStream(zip)) {
      finishHelper(zip);
    }
  }
  static void helperFinishedShieldOk() throws IOException {
    FileOutputStream file = new FileOutputStream("test.zip");
    try {
      ZipOutputStream zip = new ZipOutputStream(new Shield(file));
      try {
        finishHelper(zip);
      } finally {
        zip.close();
      }
    } finally {
      file.close();
    }
  }
}
