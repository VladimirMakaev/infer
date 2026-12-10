/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.infer;

import java.io.BufferedOutputStream;
import java.io.BufferedReader;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.FileInputStream;
import java.io.FileReader;
import java.io.FilterInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.UncheckedIOException;
import java.util.zip.GZIPInputStream;

// A child started by Runtime.exec or ProcessBuilder.start closes its pipes itself once it has
// ended, which waitFor() or exitValue() returning proves, and destroy() closes them too. A reader
// or a writer taken after that holds nothing. Before that, the pipes are the caller's to close.
public class ProcessStreams {

  String readAfterWaitForOk(String command) throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()));
    return reader.readLine();
  }

  String errorStreamAfterExitValueOk(ProcessBuilder builder) throws IOException {
    Process process = builder.start();
    int code = process.exitValue();
    BufferedReader reader =
        new BufferedReader(new InputStreamReader(process.getErrorStream(), "UTF-8"));
    return code + reader.readLine();
  }

  String readAfterDestroyOk(String command) throws IOException {
    Process process = new ProcessBuilder(command).start();
    process.destroy();
    BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()));
    return reader.readLine();
  }

  void writeAfterWaitForOk(String command) throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    PrintWriter writer = new PrintWriter(new BufferedOutputStream(process.getOutputStream()));
    writer.println("quit");
  }

  void writeThenCloseOk(String command) throws IOException, InterruptedException {
    Process process = new ProcessBuilder(command).start();
    PrintWriter writer = new PrintWriter(process.getOutputStream());
    writer.println("quit");
    writer.close();
    process.waitFor();
  }

  // the process and its end may come from helpers
  static Process finished(String command) throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    return process;
  }

  String readFinishedFromHelperOk(String command) throws IOException, InterruptedException {
    Process process = finished(command);
    BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()));
    return reader.readLine();
  }

  static BufferedReader outputOf(Process process) throws InterruptedException {
    process.waitFor();
    return new BufferedReader(new InputStreamReader(process.getInputStream()));
  }

  String readerFromHelperOk(String command) throws IOException, InterruptedException {
    BufferedReader reader = new BufferedReader(outputOf(Runtime.getRuntime().exec(command)));
    return reader.readLine();
  }

  // Must-report controls.

  // the child waits for the end of its input, which only closing the pipe gives it
  void childWaitsForEndOfInputBad() throws IOException {
    Process process = new ProcessBuilder("cat").start();
    BufferedOutputStream input = new BufferedOutputStream(process.getOutputStream());
    input.write(10);
    input.flush();
  }

  // the child may still be writing: taken before it ended, the pipe is the caller's to close
  String readBeforeWaitForBad(String command) throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()));
    String line = reader.readLine();
    process.waitFor();
    return line;
  }

  // nothing says how a process passed in was made
  String readFromProcessOfUnknownOriginBad(Process process)
      throws IOException, InterruptedException {
    process.waitFor();
    BufferedReader reader = new BufferedReader(new InputStreamReader(process.getInputStream()));
    return reader.readLine();
  }

  static class FileServingProcess extends Process {
    private final String path;

    FileServingProcess(String path) {
      this.path = path;
    }

    @Override
    public InputStream getInputStream() {
      try {
        return new FileInputStream(path);
      } catch (IOException e) {
        throw new UncheckedIOException(e);
      }
    }

    @Override
    public InputStream getErrorStream() {
      return new ByteArrayInputStream(new byte[0]);
    }

    @Override
    public OutputStream getOutputStream() {
      return new ByteArrayOutputStream();
    }

    @Override
    public int waitFor() {
      return 0;
    }

    @Override
    public int exitValue() {
      return 0;
    }

    @Override
    public void destroy() {}
  }

  // a subclass keeps its own methods, whatever the declared type of the receiver: here the file
  // the method opens is reported
  int subclassReturnsNewFileBad(String path) throws IOException {
    FileServingProcess process = new FileServingProcess(path);
    process.waitFor();
    return process.getInputStream().read();
  }

  int subclassAsProcessReturnsNewFileBad(String path) throws IOException, InterruptedException {
    Process process = new FileServingProcess(path);
    process.waitFor();
    return process.getInputStream().read();
  }

  static final class ClosingProcess extends FileServingProcess {
    private final FileInputStream file;

    ClosingProcess(FileInputStream file) {
      super("");
      this.file = file;
    }

    @Override
    public InputStream getInputStream() {
      try {
        file.close();
      } catch (IOException e) {
        throw new UncheckedIOException(e);
      }
      return new ByteArrayInputStream(new byte[0]);
    }
  }

  void subclassClosesFileOk(String path) throws IOException {
    ClosingProcess process = new ClosingProcess(new FileInputStream(path));
    process.getInputStream();
  }

  // a wrapper with a handle of its own still has to be closed
  static final class PipeAndFileStream extends FilterInputStream {
    private final InputStream file;

    PipeAndFileStream(InputStream pipe, String path) throws IOException {
      super(pipe);
      file = new FileInputStream(path);
    }

    @Override
    public void close() throws IOException {
      try {
        file.close();
      } finally {
        super.close();
      }
    }
  }

  int customWrapperOverEndedPipeBad(String command, String path)
      throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    return new PipeAndFileStream(process.getInputStream(), path).read();
  }

  // a decompressing stream creates an Inflater of its own that only close() ends
  int gzipOverEndedPipeBad(String command) throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    GZIPInputStream unzipped = new GZIPInputStream(process.getInputStream());
    return unzipped.read();
  }

  String fileReaderNotClosedBad(String path) throws IOException {
    BufferedReader reader = new BufferedReader(new FileReader(path));
    return reader.readLine();
  }

  int fileLeakBesideEndedProcessReaderBad(String command, String path)
      throws IOException, InterruptedException {
    Process process = Runtime.getRuntime().exec(command);
    process.waitFor();
    BufferedReader output = new BufferedReader(new InputStreamReader(process.getInputStream()));
    FileInputStream file = new FileInputStream(path);
    output.readLine();
    return file.read();
  }
}
