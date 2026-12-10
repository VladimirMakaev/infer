/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

// An interface in an android* package that promises nothing about the thread of its method.
package androidx.example;

import android.net.Uri;

public interface ScanEvents {
  void onScanCompleted(String path, Uri uri);
}
