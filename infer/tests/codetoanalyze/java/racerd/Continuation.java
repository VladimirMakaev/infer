/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package kotlin.coroutines;

// Minimal declaration of the stdlib interface a suspend function takes as its last parameter, for
// the shapes in ContinuationLabel.java.
public interface Continuation<T> {}
