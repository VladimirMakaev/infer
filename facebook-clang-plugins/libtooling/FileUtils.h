/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include <clang/AST/Decl.h>
#include <string>

namespace FileUtils {

/**
 * Simplify away "." and ".." elements.
 * If pathToNormalize is a relative path, it will be pre-pended with
 * currentWorkingDirectory unless currentWorkingDirectory == "".
 */
std::string makeAbsolutePath(const std::string &currentWorkingDirectory,
                             std::string path);

/**
 * Try to delete a prefix "repoRoot/" OR "sysRoot" from the given absolute path.
 * If no rule applies AND keepExternalPaths is true, return the same path,
 * otherwise return the empty string.
 */
std::string makeRelativePath(const std::string &repoRoot,
                             const std::string &sysRoot,
                             bool keepExternalPaths,
                             bool allowSiblingsToRoot,
                             const std::string &path);

/**
 * A build tool may keep its outputs under <outputRoot>/<isolation dir>/, the
 * isolation dir naming one build of several. For a relative path under
 * <outputRoot>/<some dir>/, replace <some dir> with the fixed name
 * "isolation", so that the path does not depend on which build made it; any
 * other path, or any path when outputRoot is empty, is returned as is. The
 * directory after outputRoot is replaced whatever it holds: for a tool that
 * keeps several kinds of output (or configuration hashes) right below
 * outputRoot instead, those directories are merged, so files at the same
 * place below two of them get the same made-up names.
 */
std::string canonicalizeIsolationDir(const std::string &path,
                                     const std::string &outputRoot);

} // namespace FileUtils
