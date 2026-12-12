/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include <functional>
#include <iostream>
#include <memory>
#include <stdlib.h>
#include <string>
#include <unistd.h>
#include <unordered_map>

#include <llvm/Support/Path.h>

#include "FileUtils.h"
#include "SimplePluginASTAction.h"

namespace ASTPluginLib {

/**
 * The actual prefix to prepend to environment variables (but not for the
 * command line).
 */
const std::string PluginASTOptionsBase::envPrefix = "CLANG_FRONTEND_PLUGIN__";

PluginASTOptionsBase::argmap_t PluginASTOptionsBase::makeMap(
    const std::vector<std::string> &args) {
  argmap_t map;
  for (auto arg : args) {
    size_t pos = arg.find('=');
    if (pos != std::string::npos) {
      std::string key = arg.substr(0, pos);
      std::string value = arg.substr(pos + 1);
      map[key] = value;
    }
  }
  return map;
}

bool PluginASTOptionsBase::loadString(const argmap_t &map,
                                      const char *key,
                                      std::string &val) {
  auto I = map.find(key);
  if (I != map.end()) {
    val = I->second;
    return true;
  }
  const char *s = getenv((envPrefix + key).c_str());
  if (s != nullptr) {
    val = s;
    return true;
  }
  return false;
}

bool PluginASTOptionsBase::loadBool(const argmap_t &map,
                                    const char *key,
                                    bool &val) {
  std::string s_val;
  if (loadString(map, key, s_val)) {
    errno = 0;
    val = (bool)strtol(s_val.c_str(), nullptr, 10);
    if (errno) {
      std::cerr << "[!] Failed to read a bool from " << key << "\n";
    }
    return true;
  }
  return false;
}

bool PluginASTOptionsBase::loadInt(const argmap_t &map,
                                   const char *key,
                                   long &val) {
  std::string s_val;
  if (loadString(map, key, s_val)) {
    errno = 0;
    val = strtol(s_val.c_str(), nullptr, 10);
    if (errno) {
      std::cerr << "[!] Failed to read an int from " << key << "\n";
    }
    return true;
  }
  return false;
}

bool PluginASTOptionsBase::loadUnsignedInt(const argmap_t &map,
                                           const char *key,
                                           unsigned long &val) {
  std::string s_val;
  if (loadString(map, key, s_val)) {
    errno = 0;
    val = strtoul(s_val.c_str(), nullptr, 10);
    if (errno) {
      std::cerr << "[!] Failed to read an unsigned int from " << key << "\n";
    }
    return true;
  }
  return false;
}

void PluginASTOptionsBase::loadValuesFromEnvAndMap(const argmap_t map) {
  bool needBasePath = false;

  loadBool(map, "ALLOW_SIBLINGS_TO_REPO_ROOT", allowSiblingsToRepoRoot);
  loadBool(map, "KEEP_EXTERNAL_PATHS", keepExternalPaths);
  loadString(map, "MAKE_RELATIVE_TO", repoRoot);
  loadUnsignedInt(map, "MAX_STRING_SIZE", maxStringSize);

  // Possibly override the first argument given on the command line.
  loadString(map, "OUTPUT_FILE", outputFile);

  loadBool(map, "PREPEND_CURRENT_DIR", needBasePath);
  loadBool(map, "RESOLVE_SYMLINKS", resolveSymlinks);
  loadString(map, "STRIP_ISYSROOT", iSysRoot);
  loadString(map, "NAMES_RELATIVE_TO", namesRoot);
  loadString(map, "NAMES_ISOLATION_ROOT", namesIsolationRoot);

  if (needBasePath || namesRoot != "") {
    llvm::SmallString<1024> CurrentDir;
    if (llvm::sys::fs::current_path(CurrentDir)) {
      llvm::errs() << "Failed to retrieve current working directory\n";
    } else {
      if (needBasePath) {
        basePath = CurrentDir.str().str();
      }
      namesWorkingDir = CurrentDir.str().str();
    }
  }
  if (namesRoot != "") {
    // a trailing separator names the same directory
    while (namesRoot.size() > 1 && namesRoot.back() == '/') {
      namesRoot.pop_back();
    }
    namesRoot = FileUtils::makeAbsolutePath(namesWorkingDir, namesRoot);
    llvm::SmallString<1024> RealRoot;
    bool HasRealRoot = !llvm::sys::fs::real_path(namesRoot, RealRoot);
    if (HasRealRoot && RealRoot.str() != namesRoot) {
      namesRootReal = RealRoot.str().str();
    }
    // The working directory can be spelled through a symlink (the shell's
    // PWD) while the root is not, or the other way round. Relative paths are
    // resolved against a spelling the root's prefixes match: from the root
    // when the real working directory is under the real root, else the real
    // working directory itself (the kernel resolves them physically anyway).
    // The root spelled through the working directory's symlink is another
    // prefix, once its real path is checked to be the root's.
    llvm::SmallString<1024> RealWorkingDir;
    if (HasRealRoot && namesWorkingDir != "" &&
        !llvm::sys::fs::real_path(namesWorkingDir, RealWorkingDir)) {
      llvm::StringRef Real = RealWorkingDir.str();
      llvm::StringRef Root = RealRoot.str();
      std::string Logical = namesWorkingDir;
      std::string LogicalRoot;
      if (Real == Root || Real.starts_with((Root + "/").str())) {
        std::string Suffix = Real.substr(Root.size()).str();
        namesWorkingDir = namesRoot + Suffix;
        if (llvm::StringRef(Logical).ends_with(Suffix)) {
          LogicalRoot = Logical.substr(0, Logical.size() - Suffix.size());
        }
      } else {
        namesWorkingDir = Real.str();
        if (Root.starts_with((Real + "/").str())) {
          LogicalRoot = Logical + Root.substr(Real.size()).str();
        }
      }
      llvm::SmallString<1024> RealLogicalRoot;
      if (LogicalRoot != "" && LogicalRoot != namesRoot &&
          LogicalRoot != namesRootReal &&
          !llvm::sys::fs::real_path(LogicalRoot, RealLogicalRoot) &&
          RealLogicalRoot.str() == Root) {
        namesRootLogical = LogicalRoot;
      }
    }
  }
}

std::string PluginASTOptionsBase::canonicalNamePath(
    llvm::StringRef path) const {
  if (namesRoot == "") {
    return path.str();
  }
  std::string Key = path.str();
  auto I = canonicalNameCache->find(Key);
  if (I != canonicalNameCache->end()) {
    return I->second;
  }
  // a file outside the root keeps the spelling it was given
  std::string Result = Key;
  std::string AbsPath = FileUtils::makeAbsolutePath(namesWorkingDir, Key);
  for (const std::string *Root :
       {&namesRoot, &namesRootReal, &namesRootLogical}) {
    if (*Root != "" && llvm::StringRef(AbsPath).starts_with(*Root + "/")) {
      Result = FileUtils::canonicalizeIsolationDir(
          AbsPath.substr(Root->size() + 1), namesIsolationRoot);
      break;
    }
  }
  (*canonicalNameCache)[Key] = Result;
  return Result;
}

void PluginASTOptionsBase::setObjectFile(const std::string &path) {
  objectFile = path;
  if (path != "" && outputFile.size() > 0 && outputFile[0] == '%') {
    outputFile = path + outputFile.substr(1);
  }
}

/**
 * Expects an immutable string on the heap as an argument
 * (e.g. a path extracted from a node in the AST)
 * Do not pass pointers to stack variables to this function.
 * (e.g. a .str() call on a StringRef)
 */
const std::string &PluginASTOptionsBase::normalizeSourcePath(
    const char *path) const {
  auto I = normalizationCache->find(path);
  if (I != normalizationCache->end()) {
    return I->second;
  }
  std::string &result = (*normalizationCache)[path];
  if (basePath == "") {
    result = path;
    return result;
  }
  std::string absPath = FileUtils::makeAbsolutePath(basePath, path);
  if (resolveSymlinks) {
    // if realPath is a symlink, resolve it
    char buf[2048];
    int len = readlink(absPath.c_str(), buf, sizeof(buf) - 1);
    if (len != -1) {
      buf[len] = '\0';
      absPath = buf;
    }
  }
  // By convention, relative paths are only activated when repoRoot != "".
  if (repoRoot != "") {
    result = FileUtils::makeRelativePath(repoRoot,
                                         iSysRoot,
                                         keepExternalPaths,
                                         allowSiblingsToRepoRoot,
                                         absPath);
  } else {
    result = absPath;
  }
  return result;
}

const std::string &PluginASTOptionsBase::normalizeSourcePath(
    llvm::StringRef path) const {
  return normalizeSourcePath(path.data());
}
} // namespace ASTPluginLib
