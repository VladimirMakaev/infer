/*
 * Copyright (c) Facebook, Inc. and its affiliates.
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once
#include <clang/AST/DeclVisitor.h>
#include <clang/Basic/SourceManager.h>
#include <llvm/ADT/DenseMap.h>

#include <algorithm>
#include <limits>

#include "atdlib/ATDWriter.h"
namespace ASTLib {

using namespace clang;
template <class ATDWriter>
class NamePrinter : public ConstDeclVisitor<NamePrinter<ATDWriter>> {
  typedef typename ATDWriter::ObjectScope ObjectScope;
  typedef typename ATDWriter::ArrayScope ArrayScope;
  typedef typename ATDWriter::TupleScope TupleScope;
  typedef typename ATDWriter::VariantScope VariantScope;

  const SourceManager &SM;
  ATDWriter &OF;

  struct CachedTemplateArgs {
    const TemplateArgument *Data;
    size_t Size;
    std::string Printed;
  };
  llvm::DenseMap<const NamedDecl *, CachedTemplateArgs> TemplateArgsCache;

  // The functions whose records are numbered, and the records of a function
  // that come after another one of the same name, keyed by first declaration:
  // the suffix that sets them apart. Filled one function at a time; a record
  // not in the map keeps its plain name.
  llvm::DenseMap<const DeclContext *, bool> NumberedLocalContexts;
  llvm::DenseMap<const TagDecl *, std::string> LocalRecordSuffixes;

  PrintingPolicy getPrintingPolicy();
  void numberLocalRecords(const DeclContext *Function);
  std::string localRecordSuffix(const TagDecl &D);
  void printTemplateArgList(llvm::raw_ostream &OS,
                            const NamedDecl &D,
                            const ArrayRef<TemplateArgument> Args);

 public:
  NamePrinter(const SourceManager &SM, ATDWriter &OF) : SM(SM), OF(OF) {}

  // implementation is inspired by NamedDecl::printQualifiedName
  // but with better handling for anonymous structs,unions and namespaces
  void printDeclName(const NamedDecl &D);

  void VisitNamedDecl(const NamedDecl *D);
  void VisitNamespaceDecl(const NamespaceDecl *ND);
  void VisitTagDecl(const TagDecl *TD);
  void VisitFunctionDecl(const FunctionDecl *FD);
};

// 64 bits fnv-1a
const uint64_t FNV64_hash_start = 14695981039346656037ULL;
const uint64_t FNV64_prime = 1099511628211ULL;
uint64_t fnv64Hash(const char *s, int n) {
  uint64_t hash = FNV64_hash_start;
  for (int i = 0; i < n; ++i) {
    hash ^= s[i];
    hash *= FNV64_prime;
  }
  return hash;
}

uint64_t fnv64Hash(llvm::raw_svector_ostream &OS) {
  llvm::StringRef s = OS.str();
  return fnv64Hash(s.data(), s.size());
}

const int templateLengthThreshold = 40;

// Keep only the literal prefix while hashing the exact bytes Clang prints.
class TemplateArgumentSpellingStream : public llvm::raw_ostream {
  SmallString<64> Prefix;
  uint64_t Hash = FNV64_hash_start;
  uint64_t BytesWritten = 0;

  void write_impl(const char *Data, size_t Size) override {
    if (Prefix.size() < templateLengthThreshold) {
      const size_t Keep = std::min(
          Size, static_cast<size_t>(templateLengthThreshold) - Prefix.size());
      Prefix.append(Data, Data + Keep);
    }
    for (size_t I = 0; I < Size; ++I) {
      // Preserve the original char signedness, including non-ASCII bytes.
      Hash ^= Data[I];
      Hash *= FNV64_prime;
    }
    BytesWritten += Size;
  }

  uint64_t current_pos() const override {
    return BytesWritten;
  }

 public:
  TemplateArgumentSpellingStream() : llvm::raw_ostream(true) {}

  uint64_t size() const {
    return BytesWritten;
  }

  void print(llvm::raw_ostream &OS) const {
    if (BytesWritten > templateLengthThreshold) {
      OS << "<";
      OS.write_hex(Hash);
      OS << ">";
    } else {
      OS << llvm::StringRef(Prefix.data(), Prefix.size());
    }
  }
};

template <class ATDWriter>
void NamePrinter<ATDWriter>::printTemplateArgList(
    llvm::raw_ostream &OS,
    const NamedDecl &D,
    const ArrayRef<TemplateArgument> Args) {
  auto Cached = TemplateArgsCache.find(&D);
  if (Cached != TemplateArgsCache.end() && Cached->second.Data == Args.data() &&
      Cached->second.Size == Args.size()) {
    OS << Cached->second.Printed;
    return;
  }

  TemplateArgumentSpellingStream Spelling;
  clang::printTemplateArgumentList(Spelling, Args, getPrintingPolicy());
  SmallString<64> Buf;
  llvm::raw_svector_ostream Result(Buf);
  if (Spelling.size() >
      static_cast<uint64_t>(std::numeric_limits<int>::max())) {
    // The original hash helper narrows its length to int. Preserve that
    // behavior for unusually large spellings, too.
    SmallString<64> LegacyBuf;
    llvm::raw_svector_ostream Legacy(LegacyBuf);
    clang::printTemplateArgumentList(Legacy, Args, getPrintingPolicy());
    Result << "<";
    Result.write_hex(fnv64Hash(Legacy));
    Result << ">";
  } else {
    Spelling.print(Result);
  }
  std::string Printed = Result.str().str();
  OS << Printed;
  TemplateArgsCache[&D] = {Args.data(), Args.size(), std::move(Printed)};
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::printDeclName(const NamedDecl &D) {
  const DeclContext *Ctx = D.getDeclContext();
  SmallVector<const NamedDecl *, 8> Contexts;
  Contexts.push_back(&D);

  // Don't dump full qualifier for variables declared
  // inside a function/method/block
  // For structs defined inside functions, dump fully qualified name
  if (Ctx->isFunctionOrMethod() && !isa<TagDecl>(&D)) {
    Ctx = nullptr;
  }

  while (Ctx && isa<NamedDecl>(Ctx)) {
    bool shouldPrintCtx = true;
    // skip inline namespaces when printing qualified name
    if (const NamespaceDecl *ND = dyn_cast<NamespaceDecl>(Ctx)) {
      if (ND->isInline()) {
        shouldPrintCtx = false;
      }
    }
    if (shouldPrintCtx) {
      Contexts.push_back(cast<NamedDecl>(Ctx));
    }
    Ctx = Ctx->getParent();
  }

  ArrayScope aScope(OF, Contexts.size());
  // dump list in reverse
  for (const Decl *Ctx : Contexts) {
    ConstDeclVisitor<NamePrinter<ATDWriter>>::Visit(Ctx);
  }
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::VisitNamedDecl(const NamedDecl *D) {
  OF.emitString(D->getNameAsString());
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::VisitNamespaceDecl(const NamespaceDecl *ND) {
  if (ND->isAnonymousNamespace()) {
    PresumedLoc PLoc = SM.getPresumedLoc(ND->getLocation());
    std::string file = "invalid_loc";
    if (PLoc.isValid()) {
      file = PLoc.getFilename();
    }
    OF.emitString("anonymous_namespace_" + file);
  } else {
    // for non-anonymous namespaces, fallback to normal behavior
    VisitNamedDecl(ND);
  }
}

// The name a record is printed with when it has one: its identifier, or the
// typedef naming it.
inline const IdentifierInfo *recordNameForOrdinal(const RecordDecl &R) {
  if (const IdentifierInfo *II = R.getIdentifier()) {
    return II;
  }
  if (const TypedefNameDecl *Typedef = R.getTypedefNameForAnonDecl()) {
    return Typedef->getIdentifier();
  }
  return nullptr;
}

// Whether a record belongs to a function: the function is its semantic context
// and the record it is instantiated from, followed back to the original
// pattern, belongs to a function too. An out-of-line definition of a member
// class (struct Outer::S {...}) written in the function does not: its semantic
// context is Outer, and its instantiations, one per level of nested templates,
// may be attached to the function while their original pattern is Outer's.
inline bool isLocalRecordOf(const RecordDecl &R, const DeclContext *Function) {
  if (R.getDeclContext() != Function) {
    return false;
  }
  const auto *Original = dyn_cast<CXXRecordDecl>(&R);
  if (!Original) {
    return true;
  }
  while (const CXXRecordDecl *From =
             Original->getInstantiatedFromMemberClass()) {
    Original = From;
  }
  return Original->getDeclContext()->isFunctionOrMethod();
}

// The records of a function declared anywhere below Lexical. A record belongs
// to the function even when written inside another record (struct Outer {
// struct S *p; }), an enumerator (sizeof(struct S {...}) in C), a friend
// declaration or another declaration context, so every context below the
// function is walked and the records it owns are kept. A friend's record is
// not walked into: it is declared, and walked, where it is defined.
inline void collectLocalRecords(const DeclContext *Lexical,
                                const DeclContext *Function,
                                SmallVectorImpl<const RecordDecl *> &Records) {
  for (const Decl *Member : Lexical->decls()) {
    const RecordDecl *Record = dyn_cast<RecordDecl>(Member);
    if (const auto *Friend = dyn_cast<FriendDecl>(Member)) {
      if (const TypeSourceInfo *Type = Friend->getFriendType()) {
        Record = dyn_cast_or_null<RecordDecl>(Type->getType()->getAsTagDecl());
      }
    }
    if (Record && isLocalRecordOf(*Record, Function)) {
      Records.push_back(Record);
    }
    if (const auto *Context = dyn_cast<DeclContext>(Member)) {
      collectLocalRecords(Context, Function, Records);
    }
  }
}

// Records of the same name declared in different blocks of one function are
// distinct classes, but the function is the only context printed for them.
// Number the distinct records of each name in the order of their first
// declarations: the first keeps its plain name and each later one gets the
// suffix _<n> that clang's mangling uses for the same purpose (_0 for the
// second, _1 for the third), skipping any spelling that a record of the
// function already has or was given, so that a source S_0 keeps its own name.
template <class ATDWriter>
void NamePrinter<ATDWriter>::numberLocalRecords(const DeclContext *Function) {
  SmallVector<const RecordDecl *, 8> Records;
  collectLocalRecords(Function, Function, Records);
  // a redeclaration is the same class, so records are kept by first
  // declaration; identifiers are unique per spelling, so they stand for names
  llvm::DenseMap<const TagDecl *, bool> Seen;
  llvm::DenseMap<const IdentifierInfo *, SmallVector<const TagDecl *, 2>>
      ByName;
  SmallVector<const IdentifierInfo *, 8> Names; // in the order first seen
  for (const RecordDecl *Record : Records) {
    const IdentifierInfo *Name = recordNameForOrdinal(*Record);
    const TagDecl *First = Record->getCanonicalDecl();
    if (Name && Seen.try_emplace(First, true).second) {
      auto &Same = ByName[Name];
      if (Same.empty()) {
        Names.push_back(Name);
      }
      Same.push_back(First);
    }
  }
  SmallVector<std::string, 8> Taken;
  for (const IdentifierInfo *Name : Names) {
    Taken.push_back(Name->getName().str());
  }
  for (const IdentifierInfo *Name : Names) {
    auto &Same = ByName[Name];
    if (Same.size() < 2) {
      continue;
    }
    std::stable_sort(
        Same.begin(), Same.end(), [this](const TagDecl *A, const TagDecl *B) {
          SourceLocation LA = A->getLocation(), LB = B->getLocation();
          if (LA.isInvalid() || LB.isInvalid()) {
            return LA.isValid() && LB.isInvalid();
          }
          return SM.isBeforeInTranslationUnit(LA, LB);
        });
    unsigned Next = 0;
    for (unsigned I = 1; I < Same.size(); ++I) {
      std::string Suffix;
      do {
        Suffix = "_" + std::to_string(Next++);
      } while (std::find(Taken.begin(), Taken.end(),
                         Name->getName().str() + Suffix) != Taken.end());
      Taken.push_back(Name->getName().str() + Suffix);
      LocalRecordSuffixes[Same[I]] = Suffix;
    }
  }
}

template <class ATDWriter>
std::string NamePrinter<ATDWriter>::localRecordSuffix(const TagDecl &D) {
  const auto *Record = dyn_cast<RecordDecl>(&D);
  const DeclContext *Function = D.getDeclContext();
  if (!Record || !Function->isFunctionOrMethod() ||
      !isLocalRecordOf(*Record, Function)) {
    return std::string();
  }
  if (NumberedLocalContexts.try_emplace(Function, true).second) {
    numberLocalRecords(Function);
  }
  auto Suffix = LocalRecordSuffixes.find(D.getCanonicalDecl());
  return Suffix == LocalRecordSuffixes.end() ? std::string() : Suffix->second;
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::VisitTagDecl(const TagDecl *D) {
  // heavily inspired by clang's TypePrinter::printTag() function
  SmallString<64> Buf;
  llvm::raw_svector_ostream StrOS(Buf);
  if (const IdentifierInfo *II = D->getIdentifier()) {
    StrOS << II->getName();
  } else if (TypedefNameDecl *Typedef = D->getTypedefNameForAnonDecl()) {
    StrOS << Typedef->getIdentifier()->getName();
  } else {
    if (isa<CXXRecordDecl>(D) && cast<CXXRecordDecl>(D)->isLambda()) {
      StrOS << "lambda";
    } else {
      StrOS << "anonymous_" << D->getKindName();
    }
    PresumedLoc PLoc = SM.getPresumedLoc(D->getLocation());
    if (PLoc.isValid()) {
      StrOS << "_" << PLoc.getFilename() << ':' << PLoc.getLine() << ':'
            << PLoc.getColumn();
    }
  }
  // Only a record with a name can share it: anonymous and lambda records are
  // named by their location, so they never look the function up.
  if (D->getIdentifier() || D->getTypedefNameForAnonDecl()) {
    StrOS << localRecordSuffix(*D);
  }
  if (const ClassTemplateSpecializationDecl *Spec =
          dyn_cast<ClassTemplateSpecializationDecl>(D)) {
    ArrayRef<TemplateArgument> Args;
    const TemplateArgumentList &TemplateArgs = Spec->getTemplateArgs();
    Args = TemplateArgs.asArray();
    printTemplateArgList(StrOS, *D, Args);
  }
  OF.emitString(StrOS.str().str());
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::VisitFunctionDecl(const FunctionDecl *FD) {
  std::string template_str = "";
  // add instantiated template arguments for readability
  if (const TemplateArgumentList *TemplateArgs =
          FD->getTemplateSpecializationArgs()) {
    SmallString<64> Buf;
    llvm::raw_svector_ostream StrOS(Buf);
    printTemplateArgList(StrOS, *FD, TemplateArgs->asArray());
    template_str = StrOS.str().str();
  }
  OF.emitString(FD->getNameAsString() + template_str);
}

template <class ATDWriter>
PrintingPolicy NamePrinter<ATDWriter>::getPrintingPolicy() {
  // configure what to print
  LangOptions LO;
  PrintingPolicy Policy(LO);
  // print tag types
  Policy.IncludeTagDefinition = false;
  // print fully qualified names - this is needed by PrintTemplateArgumentList
  Policy.SuppressScope = false;
  // don't print inline and anonymous namespaces
  Policy.SuppressUnwrittenScope = true;
  // print locations of anonymous tags
  Policy.AnonymousTagLocations = true;
  // don't add 'struct' inside a name regardless of language
  Policy.SuppressTagKeyword = true;

  return Policy;
}

} // end of namespace ASTLib
