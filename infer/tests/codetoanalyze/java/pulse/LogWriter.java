/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package android.util;

import java.io.FileWriter;
import java.io.IOException;
import java.io.Writer;

// A class with the name of a platform writer, supplied by the application on a plain JVM. Unlike
// the platform's, this one opens a file, so a writer over it holds an OS resource.
public class LogWriter extends Writer {
  private final FileWriter file;

  public LogWriter(int priority, String path) throws IOException {
    file = new FileWriter(path);
  }

  @Override
  public void write(char[] buf, int offset, int count) throws IOException {
    file.write(buf, offset, count);
  }

  @Override
  public void flush() throws IOException {
    file.flush();
  }

  @Override
  public void close() throws IOException {
    file.close();
  }
}
