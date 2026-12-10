/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

package codetoanalyze.java.pulse;

import java.io.IOException;
import java.io.InputStream;

// The pipes of a process are taken like the results of unknown calls: each carries the taint of
// the process, and nothing links one pipe to another.
public class ProcessPipeTaint {

  static native Process untrustedProcess();

  static native void trustedConsumer(Object input);

  static void cleanStdout(InputStream stdout) {}

  static void markStdoutUntrusted(InputStream stdout) {}

  static void untrustedPipeBad() {
    Process process = untrustedProcess();
    trustedConsumer(process.getInputStream());
  }

  static void stdoutSanitizerMustNotCleanStderrBad() {
    Process process = untrustedProcess();
    cleanStdout(process.getInputStream());
    trustedConsumer(process.getErrorStream());
  }

  static void stdoutTaintMustNotReachStderrOk() throws IOException {
    Process process = new ProcessBuilder("echo", "hello").start();
    markStdoutUntrusted(process.getInputStream());
    trustedConsumer(process.getErrorStream());
  }

  static void stdoutTaintMustNotReachStderrOfEndedProcessOk()
      throws IOException, InterruptedException {
    Process process = new ProcessBuilder("echo", "hello").start();
    process.waitFor();
    markStdoutUntrusted(process.getInputStream());
    trustedConsumer(process.getErrorStream());
  }

  static void sanitizedStdoutOk() {
    Process process = untrustedProcess();
    InputStream stdout = process.getInputStream();
    cleanStdout(stdout);
    trustedConsumer(stdout);
  }
}
