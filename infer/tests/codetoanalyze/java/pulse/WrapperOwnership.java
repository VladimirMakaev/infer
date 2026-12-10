/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import java.io.BufferedInputStream;
import java.io.BufferedReader;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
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
import java.io.PrintStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.io.Writer;
import java.net.Socket;
import java.util.jar.JarOutputStream;
import java.util.zip.DeflaterOutputStream;
import java.util.zip.ZipEntry;
import javax.crypto.Cipher;
import javax.crypto.CipherOutputStream;

// The JDK's delegating streams, readers and writers acquire nothing of their own. Over an object
// that holds no OS resource by the contract of its class, they hold none either.
public class WrapperOwnership {

  static String printWriterOverStringWriterOk() {
    StringWriter text = new StringWriter();
    PrintWriter writer = new PrintWriter(text);
    writer.println("state");
    return text.toString();
  }

  static void printWriterOverSizedStringWriterOk() {
    PrintWriter writer = new PrintWriter(new StringWriter(64));
    writer.println("state");
  }

  static byte[] printStreamOverByteArrayOk() {
    ByteArrayOutputStream bytes = new ByteArrayOutputStream();
    PrintStream stream = new PrintStream(bytes, true);
    stream.write(1);
    return bytes.toByteArray();
  }

  static String readerOverByteArrayOk(byte[] data) throws IOException {
    BufferedReader reader =
        new BufferedReader(new InputStreamReader(new ByteArrayInputStream(data)));
    return reader.readLine();
  }

  // Closing the outermost wrapper closes the stream it was built over.
  static int wrapperClosedOk(String path) throws IOException {
    BufferedInputStream buffered = new BufferedInputStream(new FileInputStream(path));
    try {
      return buffered.read();
    } finally {
      buffered.close();
    }
  }

  // The reader only wraps a stream that its caller closes, but a caller may also pass a stream
  // of unknown origin whose only obligation is this wrapper (see unclosedFileUrlThroughHelperBad).
  static String FP_readerOverCallerStreamOk(InputStream in) throws IOException {
    BufferedReader reader = new BufferedReader(new InputStreamReader(in));
    return reader.readLine();
  }

  // Closing the wrapped stream directly releases the descriptor that both of them use, but
  // closing it does not release the wrapper.
  static int FP_wrappedStreamClosedDirectlyOk(FileDescriptor fd) throws IOException {
    FileInputStream file = new FileInputStream(fd);
    BufferedInputStream buffered = new BufferedInputStream(file);
    try {
      return buffered.read();
    } finally {
      file.close();
    }
  }

  // Closing the socket closes the stream taken from it, but nothing proves that this stream is
  // the socket's own (see writerOverOverriddenSocketStreamBad).
  static void FP_writerOverSocketStreamSocketClosedOk() throws IOException {
    Socket socket = new Socket();
    try {
      PrintWriter out = new PrintWriter(socket.getOutputStream(), true);
      out.println("");
    } finally {
      socket.close();
    }
  }

  static final class ResourceFreeWriter extends Writer {
    @Override
    public void write(char[] buf, int offset, int count) {}

    @Override
    public void flush() {}

    @Override
    public void close() {}
  }

  // Nothing about this application class proves that it holds no OS resource.
  static void FP_printWriterOverResourceFreeWriterOk() {
    PrintWriter writer = new PrintWriter(new ResourceFreeWriter(), true);
    writer.println("state");
  }

  // The stream is opened here and never closed.
  static int streamNeverClosedBad(String path) throws IOException {
    FileInputStream file = new FileInputStream(path);
    return file.read();
  }

  // The wrapper owns the stream opened for it, and nothing closes either of them.
  static int wrapperOverOpenedStreamNeverClosedBad(String path) throws IOException {
    BufferedInputStream buffered = new BufferedInputStream(new FileInputStream(path));
    return buffered.read();
  }

  // Nothing models who owns the stream a URL opens, so the wrapper keeps the obligation: here the
  // URL names a file, and the stream holds its descriptor.
  static int unclosedFileUrlBad(String path) throws IOException {
    InputStream in = new File(path).toURI().toURL().openStream();
    return new BufferedInputStream(in).read();
  }

  static BufferedInputStream wrap(InputStream in) {
    return new BufferedInputStream(in);
  }

  // The same through a helper that receives the stream as a parameter.
  static int unclosedFileUrlThroughHelperBad(String path) throws IOException {
    InputStream in = new File(path).toURI().toURL().openStream();
    return wrap(in).read();
  }

  // An unknown call on the wrapped stream does not discharge the wrapper.
  static int leakAfterIdentityHashBad(String path) throws IOException {
    FileInputStream file = new FileInputStream(path);
    BufferedInputStream wrapper = new BufferedInputStream(file);
    int hash = System.identityHashCode(file);
    return hash ^ wrapper.read();
  }

  // A subclass's super(...) call over a resource-free stream says nothing about what the
  // subclass acquires.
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

  // An override of a socket's stream accessor may return a stream of its own, which closing the
  // socket does not close.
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

  // A writer over a file it opens by name is a resource of its own.
  static void writerOpenedByNameNeverClosedBad(String path) throws IOException {
    PrintWriter writer = new PrintWriter(path);
    writer.println("state");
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

  // A filter subclass may open a second file in its constructor, which closing the stream it
  // filters does not close.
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

  // A compressing stream holds a native compressor of its own, which closing the stream under it
  // does not release.
  static void deflaterLeftOpenAfterStreamClosedBad(String path) throws IOException {
    FileOutputStream file = new FileOutputStream(path);
    DeflaterOutputStream deflater = new DeflaterOutputStream(file);
    try {
      deflater.write(1);
    } finally {
      file.close();
    }
  }

  // A JAR writer holds a compressor of its own over the stream it is given, and nothing closes
  // either of them.
  static void jarWriterNeverClosedBad(String path) throws IOException {
    JarOutputStream jar = new JarOutputStream(new FileOutputStream(path));
    jar.putNextEntry(new ZipEntry("x"));
  }
}
