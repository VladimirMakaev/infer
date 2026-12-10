/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import android.app.Service;
import android.content.Intent;
import android.os.Binder;
import android.os.IBinder;
import android.os.ParcelFileDescriptor;
import java.io.BufferedInputStream;
import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.Closeable;
import java.io.File;
import java.io.FileDescriptor;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.FilterInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.ObjectInputStream;
import java.io.OutputStream;
import java.io.OutputStreamWriter;
import java.io.PrintStream;
import java.io.PrintWriter;
import java.io.RandomAccessFile;
import java.io.StringWriter;
import java.io.Writer;
import java.net.Socket;
import java.nio.charset.Charset;
import java.nio.charset.CharsetEncoder;
import java.util.jar.JarOutputStream;
import java.util.zip.DeflaterOutputStream;
import java.util.zip.ZipEntry;
import javax.crypto.Cipher;
import javax.crypto.CipherOutputStream;

// Who has to close a stream built over another one. The _bad methods are leaks that must stay
// reported; the FP_ and FN_ methods are where the obligation is put on the wrong procedure today.
public class ResourceObligations {

  // A stream opened through a call that no model describes: the wrapper is the only obligation.
  static int unclosedFileUrlBad(String path) throws IOException {
    InputStream in = new File(path).toURI().toURL().openStream();
    return new BufferedInputStream(in).read();
  }

  static BufferedInputStream wrap(InputStream in) {
    return new BufferedInputStream(in);
  }

  // The same through a helper that returns the wrapper.
  static int unclosedFileUrlThroughHelperBad(String path) throws IOException {
    InputStream in = new File(path).toURI().toURL().openStream();
    return wrap(in).read();
  }

  // The helper reads through a wrapper over a stream its caller owns, and drops the wrapper.
  static int FP_readBufferedOk(InputStream in) throws IOException {
    return new BufferedInputStream(in).read();
  }

  // The caller never closes the stream it opened; the leak belongs here, not in the helper.
  static int FN_unclosedFileUrlThroughDroppingHelperBad(String path) throws IOException {
    InputStream in = new File(path).toURI().toURL().openStream();
    return FP_readBufferedOk(in);
  }

  static int ownedStreamThroughDroppingHelperOk(String path) throws IOException {
    FileInputStream in = new FileInputStream(path);
    try {
      return FP_readBufferedOk(in);
    } finally {
      in.close();
    }
  }

  // An unknown call on the wrapped stream does not discharge the wrapper.
  static int leakAfterIdentityHashBad(String path) throws IOException {
    FileInputStream file = new FileInputStream(path);
    BufferedInputStream wrapper = new BufferedInputStream(file);
    int hash = System.identityHashCode(file);
    return hash ^ wrapper.read();
  }

  // A writer subclass may open a file in its constructor.
  static final class FileBackedWriter extends Writer {
    private final FileOutputStream out;

    FileBackedWriter(int mode, String path) throws IOException {
      out = new FileOutputStream(path, mode != 0);
    }

    @Override
    public void write(char[] buf, int offset, int count) throws IOException {
      out.write(count);
    }

    @Override
    public void flush() {}

    @Override
    public void close() throws IOException {
      out.close();
    }
  }

  static void fileBackedWriterNeverClosedBad(String path) throws IOException {
    Writer writer = new FileBackedWriter(0, path);
    writer.write("state");
  }

  // A filter subclass may open a second file, which closing the stream it filters leaves open.
  static final class CopyingInputStream extends FilterInputStream {
    private final FileOutputStream copy;

    CopyingInputStream(InputStream in, String copyPath) throws IOException {
      super(in);
      copy = new FileOutputStream(copyPath);
    }

    @Override
    public void close() throws IOException {
      super.close();
      copy.close();
    }
  }

  static int copyingStreamLeftOpenBad(String path, String copyPath) throws IOException {
    FileInputStream file = new FileInputStream(path);
    CopyingInputStream copying = new CopyingInputStream(file, copyPath);
    try {
      return copying.read();
    } finally {
      file.close();
    }
  }

  // A subclass's super(...) call over a resource-free stream says nothing about the subclass.
  static final class FileBackedBuffer extends BufferedInputStream {
    private final InputStream file;

    FileBackedBuffer() throws IOException {
      super(new ByteArrayInputStream(new byte[0]));
      file = new File("input.txt").toURI().toURL().openStream();
    }

    @Override
    public int read() throws IOException {
      return file.read();
    }

    @Override
    public void close() throws IOException {
      try {
        super.close();
      } finally {
        file.close();
      }
    }
  }

  static int unclosedSubclassBad() throws IOException {
    return new FileBackedBuffer().read();
  }

  // A subclass of a resource-free writer may open a file.
  static final class FileBackedStringWriter extends StringWriter {
    private final FileOutputStream out;

    FileBackedStringWriter(String path) throws IOException {
      super(16);
      out = new FileOutputStream(path);
    }

    @Override
    public void close() throws IOException {
      out.close();
    }
  }

  static void stringWriterSubclassOpeningFileBad(String path) throws IOException {
    Writer writer = new FileBackedStringWriter(path);
    writer.write("state");
  }

  // An override of a socket's stream accessor may return a stream that closing the socket leaves
  // open.
  static final class FileSocket extends Socket {
    private final String path;

    FileSocket(String path) {
      this.path = path;
    }

    @Override
    public OutputStream getOutputStream() throws IOException {
      return new FileOutputStream(path);
    }
  }

  static void writerOverOverriddenSocketStreamBad(String path) throws IOException {
    Socket socket = new FileSocket(path);
    try {
      PrintWriter out = new PrintWriter(socket.getOutputStream(), true);
      out.println("");
    } finally {
      socket.close();
    }
  }

  // Closing a cipher stream finishes the cipher, which closing the stream under it does not do.
  static void cipherStreamLeftOpenBad(OutputStream out, Cipher cipher) throws IOException {
    CipherOutputStream encrypted = new CipherOutputStream(out, cipher);
    encrypted.write(1);
  }

  static void cipherStreamLeftOpenAfterStreamClosedBad(String path, Cipher cipher)
      throws IOException {
    FileOutputStream file = new FileOutputStream(path);
    CipherOutputStream encrypted = new CipherOutputStream(file, cipher);
    try {
      encrypted.write(1);
    } finally {
      file.close();
    }
  }

  // A compressing stream holds a native compressor of its own.
  static void deflaterLeftOpenAfterStreamClosedBad(String path) throws IOException {
    FileOutputStream file = new FileOutputStream(path);
    DeflaterOutputStream deflater = new DeflaterOutputStream(file);
    try {
      deflater.write(1);
    } finally {
      file.close();
    }
  }

  static void jarWriterNeverClosedBad(String path) throws IOException {
    JarOutputStream jar = new JarOutputStream(new FileOutputStream(path));
    jar.putNextEntry(new ZipEntry("x"));
  }

  // A caller-supplied encoder or charset runs code of its own when the writer is written to and
  // closed.
  static void encoderWriterLeftOpenBad(CharsetEncoder encoder) throws IOException {
    OutputStreamWriter writer = new OutputStreamWriter(new ByteArrayOutputStream(), encoder);
    writer.write("x");
  }

  static void printStreamWithCharsetLeftOpenBad(Charset charset) {
    PrintStream stream = new PrintStream(new ByteArrayOutputStream(), true, charset);
    stream.write(1);
  }

  static void printWriterWithCharsetLeftOpenBad(Charset charset) {
    PrintWriter writer = new PrintWriter(new ByteArrayOutputStream(), true, charset);
    writer.println("x");
  }

  // A class with a platform writer's name, supplied by the application, may open a file.
  static void sameNameLogWriterOpeningFileBad(String path) throws IOException {
    PrintWriter writer = new PrintWriter(new android.util.LogWriter(1, path));
    writer.println("x");
  }

  // readLine keeps the reader tracked: nothing closes the buffered reader or the reader under it.
  static String bufferedReaderOverOpenReaderReadLineBad(File file) throws IOException {
    InputStreamReader inputStreamReader = new InputStreamReader(new FileInputStream(file));
    BufferedReader reader = new BufferedReader(inputStreamReader);
    return reader.readLine();
  }

  static int wrapperOverOpenedStreamNeverClosedBad(String path) throws IOException {
    BufferedInputStream buffered = new BufferedInputStream(new FileInputStream(path));
    return buffered.read();
  }

  // The stream leaks when the wrapper's constructor throws before taking the stream over.
  static void wrapperConstructorThrowsBad(String path) throws IOException {
    ObjectInputStream in = new ObjectInputStream(new FileInputStream(path));
    in.close();
  }

  // The stream leaks when a read throws before any wrapper takes it over.
  static void streamLeakedBeforeWrappingBad(String path) throws IOException {
    FileInputStream file = new FileInputStream(path);
    file.read();
    BufferedInputStream buffered = new BufferedInputStream(file);
    buffered.close();
  }

  // The reader only wraps a stream its caller owns and closes.
  static String FP_readerOverCallerStreamOk(InputStream in) throws IOException {
    BufferedReader reader = new BufferedReader(new InputStreamReader(in));
    return reader.readLine();
  }

  // Closing the wrapped stream directly releases the descriptor both of them use.
  static int FP_wrappedStreamClosedDirectlyOk(FileDescriptor fd) throws IOException {
    FileInputStream file = new FileInputStream(fd);
    BufferedInputStream buffered = new BufferedInputStream(file);
    try {
      return buffered.read();
    } finally {
      file.close();
    }
  }

  static void closeQuietly(Closeable closeable) {
    try {
      closeable.close();
    } catch (IOException e) {
    }
  }

  // A helper closes the stream under the writers, which hold nothing else.
  static void FP_wrapperOverStreamClosedByHelperOk(String path) throws IOException {
    FileOutputStream stream = new FileOutputStream(path);
    BufferedWriter writer = new BufferedWriter(new OutputStreamWriter(stream));
    try {
      writer.write("x");
      writer.flush();
    } finally {
      closeQuietly(stream);
    }
  }

  // Closing the socket closes the stream taken from it, and the writer over it holds nothing else.
  static void FP_writerOverSocketStreamSocketClosedOk(String host, int port) throws IOException {
    Socket socket = new Socket(host, port);
    try {
      PrintWriter out = new PrintWriter(socket.getOutputStream(), true);
      out.println("");
    } finally {
      socket.close();
    }
  }

  // Writers and streams over objects that hold no OS resource.
  static String FP_printWriterOverStringWriterOk() {
    StringWriter text = new StringWriter();
    PrintWriter writer = new PrintWriter(text);
    writer.println("state");
    return text.toString();
  }

  static void FP_printWriterOverSizedStringWriterOk() {
    PrintWriter writer = new PrintWriter(new StringWriter(64));
    writer.println("state");
  }

  static byte[] FP_printStreamOverByteArrayOk() {
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    PrintStream stream = new PrintStream(bytes, true);
    stream.write(1);
    return bytes.toByteArray();
  }

  static String FP_readerOverByteArrayOk(byte[] data) throws IOException {
    BufferedReader reader =
        new BufferedReader(new InputStreamReader(new ByteArrayInputStream(data)));
    return reader.readLine();
  }

  static final class ResourceFreeWriter extends Writer {
    @Override
    public void write(char[] buf, int offset, int count) {}

    @Override
    public void flush() {}

    @Override
    public void close() {}
  }

  static void FP_printWriterOverResourceFreeWriterOk() {
    PrintWriter writer = new PrintWriter(new ResourceFreeWriter(), true);
    writer.println("state");
  }

  // Descriptors: the framework lends dump() its descriptor and closes it after the call.

  // The method opened the descriptor itself and never closes it.
  static int ownDescriptorNeverClosedBad(String path) throws IOException {
    FileInputStream in = new FileInputStream(new RandomAccessFile(path, "r").getFD());
    return in.read();
  }

  static final class OwnDescriptorInDumpBad extends Binder {
    @Override
    protected void dump(FileDescriptor fd, PrintWriter fout, String[] args) {
      try {
        ParcelFileDescriptor own =
            ParcelFileDescriptor.open(
                new File("/data/state"), ParcelFileDescriptor.MODE_READ_ONLY);
        FileInputStream in = new FileInputStream(own.getFileDescriptor());
        fout.println(in.read());
      } catch (IOException e) {
      }
    }
  }

  static final class OwnFileInDumpBad extends Binder {
    @Override
    protected void dump(FileDescriptor fd, PrintWriter fout, String[] args) {
      try {
        FileOutputStream log = new FileOutputStream("/data/dump.log");
        log.write(1);
      } catch (IOException e) {
      }
    }
  }

  // Not a framework method: whoever calls it decides who owns the descriptor.
  static final class FP_PlainDumperOk {
    void dump(FileDescriptor fd, PrintWriter pw, String[] args) {
      PrintWriter out = new PrintWriter(new FileOutputStream(fd));
      out.println("state");
      out.flush();
    }
  }

  static void plainDumperOverOwnDescriptorBad(String path) throws IOException {
    RandomAccessFile file = new RandomAccessFile(path, "rw");
    new FP_PlainDumperOk().dump(file.getFD(), null, null);
  }

  static void FP_dumpToOk(FileDescriptor fd) {
    PrintWriter out = new PrintWriter(new FileOutputStream(fd));
    out.println("state");
    out.flush();
  }

  static final class DumpThroughHelperOk extends Binder {
    @Override
    protected void dump(FileDescriptor fd, PrintWriter fout, String[] args) {
      FP_dumpToOk(fd);
    }
  }

  static void FN_unknownDescriptorThroughHelperBad(File file) throws IOException {
    ParcelFileDescriptor pfd =
        ParcelFileDescriptor.open(file, ParcelFileDescriptor.MODE_WRITE_ONLY);
    FP_dumpToOk(pfd.getFileDescriptor());
  }

  static final class FP_DumpToLentDescriptorOk extends Binder {
    @Override
    protected void dump(FileDescriptor fd, PrintWriter fout, String[] args) {
      PrintWriter out = new PrintWriter(new FileOutputStream(fd));
      out.println("state");
      out.flush();
    }
  }

  static final class FP_UnknownCallOnLentDescriptorOk extends Binder {
    @Override
    protected void dump(FileDescriptor fd, PrintWriter fout, String[] args) {
      if (!fd.valid()) {
        return;
      }
      try {
        FileOutputStream out = new FileOutputStream(fd);
        out.write(1);
      } catch (IOException e) {
      }
    }
  }

  static final class FP_ServiceDumpReadsLentDescriptorOk extends Service {
    @Override
    public IBinder onBind(Intent intent) {
      return null;
    }

    @Override
    protected void dump(FileDescriptor fd, PrintWriter writer, String[] args) {
      try {
        writer.println(new FileInputStream(fd).read());
      } catch (IOException e) {
      }
    }
  }
}
