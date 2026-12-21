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
    // Printed is a <hex> digest, not the spelling of the list
    bool IsDigest;
  };
  llvm::DenseMap<const NamedDecl *, CachedTemplateArgs> TemplateArgsCache;
  llvm::DenseMap<const ClassTemplateSpecializationDecl *, uint64_t>
      LowerBoundCache;

  PrintingPolicy getPrintingPolicy();
  void printTemplateArgList(llvm::raw_ostream &OS,
                            const NamedDecl &D,
                            const ArrayRef<TemplateArgument> Args);
  // The cached printed form of D's template argument list Args. The reference
  // is valid until the next call (the cache may grow).
  const CachedTemplateArgs &templateArgList(
      const NamedDecl &D, const ArrayRef<TemplateArgument> Args);
  // A list is composed when one of its type arguments is, through the
  // pointers and references of its canonical type, a class template
  // specialization whose own list is printed as a digest, and when its
  // spelling is provably longer than templateLengthThreshold, so that it
  // would be printed as a digest anyway. It is then hashed from a composed
  // input that writes such an argument by its digest, without spelling the
  // nested arguments again. Every other list keeps its spelling or the digest
  // of its spelling. Deciding prints nothing.
  bool composesArg(const TemplateArgument &A);
  bool composesType(QualType T);
  // Lower bounds on the length of the spelling Clang prints, from the
  // structure of the arguments: they never exceed the real length.
  uint64_t listLowerBound(const ArrayRef<TemplateArgument> Args);
  void argLowerBound(const TemplateArgument &A, uint64_t &Sum, uint64_t &N);
  uint64_t typeLowerBound(QualType T);
  uint64_t specLowerBound(const ArrayRef<TemplateArgument> Args,
                          const TemplateParameterList *Params);
  uint64_t declLowerBound(const ClassTemplateSpecializationDecl &S);
  uint64_t argsLowerBound(const ClassTemplateSpecializationDecl &S);
  // The composed hash input: every element is framed by a kind tag starting
  // with \x01, a byte no spelling contains, so a literal spelling never reads
  // as a digest or as an enclosing component. A tag is written "\x01" "A":
  // a hex escape would also take the letters A-F.
  void writeComposedArg(llvm::raw_ostream &OS,
                        const TemplateArgument &A,
                        const PrintingPolicy &Policy,
                        bool &First);
  void writeComposedType(llvm::raw_ostream &OS, QualType T);
  void writeComposedContext(llvm::raw_ostream &OS, const DeclContext *DC);
  void writeTaggedList(llvm::raw_ostream &OS,
                       const NamedDecl &D,
                       const ArrayRef<TemplateArgument> Args);
  void writeTagName(llvm::raw_ostream &OS, const TagDecl &D);
  void writeTagBaseName(llvm::raw_ostream &OS, const TagDecl &D);
  std::string anonymousNamespaceName(const NamespaceDecl &ND);
  // D, a specialization of a template of external linkage on Args, has
  // internal linkage, and an argument names a unit entity.
  bool isUnitLocal(const NamedDecl &D, const ArrayRef<TemplateArgument> Args);
  // A, T, V or D names a unit entity: an entity of internal linkage that owes
  // it to an anonymous namespace or to static storage, not to a lambda.
  bool namesUnitEntity(const TemplateArgument &A);
  bool typeNamesUnitEntity(QualType T);
  bool valueNamesUnitEntity(const APValue &V);
  bool declNamesUnitEntity(const Decl *D);
  // the answers so far of typeNamesUnitEntity and declNamesUnitEntity
  llvm::DenseMap<const Type *, bool> TypeNamesUnitEntity;
  llvm::DenseMap<const Decl *, bool> DeclNamesUnitEntity;
  // The unit's main file, relative to UnitRoot when it is under it.
  const std::string &unitIdentity();

  // the directory unit identities are relative to, empty for none
  const std::string UnitRoot;
  std::string UnitIdentity;
  bool HasUnitIdentity = false;

 public:
  NamePrinter(const SourceManager &SM,
              ATDWriter &OF,
              const std::string &UnitRoot = "")
      : SM(SM), OF(OF), UnitRoot(UnitRoot) {}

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

  uint64_t hash() const {
    return Hash;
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
  OS << templateArgList(D, Args).Printed;
}

template <class ATDWriter>
const typename NamePrinter<ATDWriter>::CachedTemplateArgs &
NamePrinter<ATDWriter>::templateArgList(const NamedDecl &D,
                                        const ArrayRef<TemplateArgument> Args) {
  auto Cached = TemplateArgsCache.find(&D);
  if (Cached != TemplateArgsCache.end() && Cached->second.Data == Args.data() &&
      Cached->second.Size == Args.size()) {
    return Cached->second;
  }

  const PrintingPolicy Policy = getPrintingPolicy();
  SmallString<64> Buf;
  llvm::raw_svector_ostream Result(Buf);
  bool IsDigest = true;
  // Two units may print the same list for their own specializations, on their
  // own type of an anonymous namespace for instance, which must not get one
  // name: such a list is hashed together with the unit, after its spelling.
  const bool UnitLocal = isUnitLocal(D, Args);
  // deciding may compute (and cache) the lists of nested specializations
  if (llvm::any_of(Args,
                   [this](const TemplateArgument &A) {
                     return composesArg(A);
                   }) &&
      listLowerBound(Args) > static_cast<uint64_t>(templateLengthThreshold)) {
    TemplateArgumentSpellingStream Composed;
    Composed << "\x01<";
    bool First = true;
    for (const TemplateArgument &A : Args) {
      writeComposedArg(Composed, A, Policy, First);
    }
    Composed << "\x01>";
    if (UnitLocal) {
      Composed << "\x01" "U" << unitIdentity();
    }
    // Written as <d, 14 hex digits, l>: a decimal digit first (no type or
    // identifier starts with one) and a letter last (no decimal number ends
    // with one), so it never reads as a literal argument list, and it keeps
    // the 16 hex characters of a digest.
    const uint64_t H = Composed.hash();
    Result << "<" << static_cast<char>('0' + (H >> 60) % 10);
    for (int Shift = 56; Shift >= 4; Shift -= 4) {
      Result << "0123456789abcdef"[(H >> Shift) & 0xF];
    }
    Result << static_cast<char>('a' + (H & 0xF) % 6) << ">";
  } else {
    TemplateArgumentSpellingStream Spelling;
    clang::printTemplateArgumentList(Spelling, Args, Policy);
    if (UnitLocal) {
      Spelling << "\x01" "U" << unitIdentity();
      Result << "<";
      Result.write_hex(Spelling.hash());
      Result << ">";
    } else if (Spelling.size() >
               static_cast<uint64_t>(std::numeric_limits<int>::max())) {
      // The original hash helper narrows its length to int. Preserve that
      // behavior for unusually large spellings, too.
      SmallString<64> LegacyBuf;
      llvm::raw_svector_ostream Legacy(LegacyBuf);
      clang::printTemplateArgumentList(Legacy, Args, Policy);
      Result << "<";
      Result.write_hex(fnv64Hash(Legacy));
      Result << ">";
    } else {
      Spelling.print(Result);
      IsDigest =
          Spelling.size() > static_cast<uint64_t>(templateLengthThreshold);
    }
  }
  // the recursive lookups above may have added entries: look the slot up now
  CachedTemplateArgs &Entry = TemplateArgsCache[&D];
  Entry = {Args.data(), Args.size(), Result.str().str(), IsDigest};
  return Entry;
}

template <class ATDWriter>
bool NamePrinter<ATDWriter>::composesArg(const TemplateArgument &A) {
  if (A.getKind() == TemplateArgument::Pack) {
    return llvm::any_of(A.pack_elements(), [this](const TemplateArgument &E) {
      return composesArg(E);
    });
  }
  return A.getKind() == TemplateArgument::Type && composesType(A.getAsType());
}

template <class ATDWriter>
bool NamePrinter<ATDWriter>::composesType(QualType T) {
  const Type *Ty = T.getCanonicalType().getTypePtr();
  while (true) {
    if (const auto *P = dyn_cast<PointerType>(Ty)) {
      Ty = P->getPointeeType().getCanonicalType().getTypePtr();
    } else if (const auto *R = dyn_cast<ReferenceType>(Ty)) {
      Ty = R->getPointeeType().getCanonicalType().getTypePtr();
    } else {
      break;
    }
  }
  const auto *Rec = dyn_cast<RecordType>(Ty);
  const auto *S =
      Rec ? dyn_cast<ClassTemplateSpecializationDecl>(Rec->getDecl()) : nullptr;
  if (S == nullptr) {
    return false;
  }
  // A heuristic that may decline composition: a list of a few integers is
  // taken as short and not spelled to find out (most integers print in at
  // most 24 characters; an enumerator or a wide type can print longer).
  uint64_t Bound = 2, N = 0;
  bool OnlyIntegers = true;
  for (const TemplateArgument &A : S->getTemplateArgs().asArray()) {
    if (A.getKind() != TemplateArgument::Integral) {
      OnlyIntegers = false;
      break;
    }
    Bound += 24 + (N++ > 0 ? 2 : 0);
  }
  if (OnlyIntegers &&
      Bound <= static_cast<uint64_t>(templateLengthThreshold)) {
    return false;
  }
  return templateArgList(*S, S->getTemplateArgs().asArray()).IsDigest;
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::writeComposedArg(llvm::raw_ostream &OS,
                                              const TemplateArgument &A,
                                              const PrintingPolicy &Policy,
                                              bool &First) {
  if (A.getKind() == TemplateArgument::Pack) {
    for (const TemplateArgument &Element : A.pack_elements()) {
      writeComposedArg(OS, Element, Policy, First);
    }
    return;
  }
  if (!First) {
    OS << "\x01,";
  }
  First = false;
  if (A.getKind() == TemplateArgument::Type && composesType(A.getAsType())) {
    OS << "\x01T";
    writeComposedType(OS, A.getAsType());
  } else {
    OS << "\x01" "A";
    A.print(Policy, OS, /*IncludeType=*/true);
  }
}

// Written layer by layer on the canonical type, each layer with its own
// qualifiers: `const L *` (pointer to const) and `L * const` (const pointer)
// stay apart. Only reached for a type that composes, so the layers end at a
// class template specialization whose list is a digest: it is written with
// its declaration context, its name and that digest.
template <class ATDWriter>
void NamePrinter<ATDWriter>::writeComposedType(llvm::raw_ostream &OS,
                                               QualType T) {
  const QualType C = T.getCanonicalType();
  const std::string Quals = C.getLocalQualifiers().getAsString();
  const Type *Ty = C.getTypePtr();
  if (const auto *P = dyn_cast<PointerType>(Ty)) {
    OS << "\x01P" << Quals << "\x01";
    writeComposedType(OS, P->getPointeeType());
    return;
  }
  if (const auto *R = dyn_cast<ReferenceType>(Ty)) {
    OS << (isa<LValueReferenceType>(R) ? "\x01L" : "\x01X");
    writeComposedType(OS, R->getPointeeType());
    return;
  }
  const auto *S = cast<ClassTemplateSpecializationDecl>(
      cast<RecordType>(Ty)->getDecl());
  OS << "\x01S" << Quals << "\x01";
  writeComposedContext(OS, S->getDeclContext());
  OS << "\x01N" << S->getName();
  writeTaggedList(OS, *S, S->getTemplateArgs().asArray());
}

// The enclosing namespaces, classes and functions, outermost first, each with
// its kind; an enclosing specialization's list is written with whether it is
// a digest or a spelling.
template <class ATDWriter>
void NamePrinter<ATDWriter>::writeComposedContext(llvm::raw_ostream &OS,
                                                  const DeclContext *DC) {
  if (DC == nullptr || DC->isTranslationUnit()) {
    return;
  }
  writeComposedContext(OS, DC->getParent());
  if (const auto *ND = dyn_cast<NamespaceDecl>(DC)) {
    OS << "\x01M"
       << (ND->isAnonymousNamespace() ? anonymousNamespaceName(*ND)
                                      : ND->getNameAsString());
  } else if (const auto *TD = dyn_cast<TagDecl>(DC)) {
    OS << "\x01" "C";
    writeTagBaseName(OS, *TD);
    if (const auto *Spec = dyn_cast<ClassTemplateSpecializationDecl>(TD)) {
      writeTaggedList(OS, *Spec, Spec->getTemplateArgs().asArray());
    }
  } else if (const auto *FD = dyn_cast<FunctionDecl>(DC)) {
    OS << "\x01" "F" << FD->getNameAsString();
    if (const TemplateArgumentList *TA = FD->getTemplateSpecializationArgs()) {
      writeTaggedList(OS, *FD, TA->asArray());
    }
  } else if (const auto *Named = dyn_cast<NamedDecl>(DC)) {
    OS << "\x01O" << Named->getNameAsString();
  }
  // a context without a name (an extern "C" block, ...) adds nothing
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::writeTaggedList(
    llvm::raw_ostream &OS,
    const NamedDecl &D,
    const ArrayRef<TemplateArgument> Args) {
  const CachedTemplateArgs &List = templateArgList(D, Args);
  OS << (List.IsDigest ? "\x01" "D" : "\x01" "A") << List.Printed;
}

namespace {
const uint64_t LowerBoundCap = uint64_t(1) << 40;

uint64_t addBounded(uint64_t A, uint64_t B) {
  return A + B < LowerBoundCap ? A + B : LowerBoundCap;
}

bool hasDefaultArgument(const NamedDecl *Param) {
  if (const auto *T = dyn_cast<TemplateTypeParmDecl>(Param)) {
    return T->hasDefaultArgument();
  }
  if (const auto *N = dyn_cast<NonTypeTemplateParmDecl>(Param)) {
    return N->hasDefaultArgument();
  }
  if (const auto *TT = dyn_cast<TemplateTemplateParmDecl>(Param)) {
    return TT->hasDefaultArgument();
  }
  return false;
}
} // namespace

// The list as the legacy path prints it: every argument, between "<" and ">",
// separated by ", ".
template <class ATDWriter>
uint64_t NamePrinter<ATDWriter>::listLowerBound(
    const ArrayRef<TemplateArgument> Args) {
  uint64_t Sum = 2, N = 0;
  for (const TemplateArgument &A : Args) {
    argLowerBound(A, Sum, N);
  }
  return addBounded(Sum, N > 1 ? 2 * (N - 1) : 0);
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::argLowerBound(const TemplateArgument &A,
                                           uint64_t &Sum,
                                           uint64_t &N) {
  switch (A.getKind()) {
  case TemplateArgument::Pack:
    for (const TemplateArgument &Element : A.pack_elements()) {
      argLowerBound(Element, Sum, N);
    }
    return;
  case TemplateArgument::Null:
    return;
  case TemplateArgument::Type:
    Sum = addBounded(Sum, typeLowerBound(A.getAsType()));
    break;
  default:
    Sum = addBounded(Sum, 1);
    break;
  }
  N += 1;
}

// One character for a type Clang may print by a name of its own (typedefs,
// aliases, preferred names, written arguments of explicit specializations);
// the structure of canonical pointers, references, arrays and class template
// specializations otherwise, with default arguments left out.
template <class ATDWriter>
uint64_t NamePrinter<ATDWriter>::typeLowerBound(QualType T) {
  if (T.isNull()) {
    return 0;
  }
  const Type *Ty = T.getTypePtr();
  if (const auto *Subst = dyn_cast<SubstTemplateTypeParmType>(Ty)) {
    return typeLowerBound(Subst->getReplacementType());
  }
  if (const auto *Elaborated = dyn_cast<ElaboratedType>(Ty)) {
    // the written qualifier replaces the scope Clang would print otherwise
    const QualType Named = Elaborated->getNamedType();
    if (const auto *Rec = dyn_cast<RecordType>(Named.getTypePtr())) {
      if (const auto *S =
              dyn_cast<ClassTemplateSpecializationDecl>(Rec->getDecl())) {
        return argsLowerBound(*S);
      }
    }
    return typeLowerBound(Named);
  }
  if (const auto *TST = dyn_cast<TemplateSpecializationType>(Ty)) {
    const TemplateDecl *TD = TST->getTemplateName().getAsTemplateDecl();
    return specLowerBound(TST->template_arguments(),
                          TD ? TD->getTemplateParameters() : nullptr);
  }
  if (!Ty->isCanonicalUnqualified()) {
    return 1;
  }
  if (const auto *P = dyn_cast<PointerType>(Ty)) {
    return addBounded(1, typeLowerBound(P->getPointeeType()));
  }
  if (const auto *R = dyn_cast<ReferenceType>(Ty)) {
    return addBounded(1, typeLowerBound(R->getPointeeType()));
  }
  if (const auto *A = dyn_cast<ConstantArrayType>(Ty)) {
    return addBounded(2, typeLowerBound(A->getElementType()));
  }
  if (const auto *Rec = dyn_cast<RecordType>(Ty)) {
    if (const auto *S =
            dyn_cast<ClassTemplateSpecializationDecl>(Rec->getDecl())) {
      return declLowerBound(*S);
    }
  }
  return 1;
}

// A name, "<" and ">", and the arguments left after dropping the trailing
// ones whose parameter has a default (Clang may elide those).
template <class ATDWriter>
uint64_t NamePrinter<ATDWriter>::specLowerBound(
    const ArrayRef<TemplateArgument> Args,
    const TemplateParameterList *Params) {
  size_t Kept = Params == nullptr ? 0 : Args.size();
  while (Kept > 0 && (Kept > Params->size() ||
                      hasDefaultArgument(Params->getParam(Kept - 1)))) {
    --Kept;
  }
  uint64_t Sum = 3, N = 0;
  for (const TemplateArgument &A : Args.take_front(Kept)) {
    argLowerBound(A, Sum, N);
  }
  return addBounded(Sum, N > 1 ? 2 * (N - 1) : 0);
}

template <class ATDWriter>
uint64_t NamePrinter<ATDWriter>::declLowerBound(
    const ClassTemplateSpecializationDecl &S) {
  auto Cached = LowerBoundCache.find(&S);
  if (Cached != LowerBoundCache.end()) {
    return Cached->second;
  }
  uint64_t Bound = argsLowerBound(S);
  if (Bound > 1) {
    // the enclosing classes are printed with the name; an enclosing
    // specialization's bound already covers the classes around it
    for (const DeclContext *DC = S.getDeclContext(); DC != nullptr;
         DC = DC->getParent()) {
      if (const auto *E = dyn_cast<ClassTemplateSpecializationDecl>(DC)) {
        Bound = addBounded(Bound, addBounded(declLowerBound(*E), 2));
        break;
      }
      if (const auto *R = dyn_cast<RecordDecl>(DC)) {
        if (R->getIdentifier() == nullptr &&
            R->getTypedefNameForAnonDecl() == nullptr) {
          break; // Clang prints no scope from an unnamed class outwards
        }
        Bound = addBounded(Bound, 3);
      }
    }
  }
  LowerBoundCache[&S] = Bound;
  return Bound;
}

// The specialization's name and arguments, without its scope. One character
// when Clang may print it by another name: a preferred name, or the
// arguments as written of an explicit specialization or instantiation
// (`template struct Foo<Alias>;`, also `extern template`).
template <class ATDWriter>
uint64_t NamePrinter<ATDWriter>::argsLowerBound(
    const ClassTemplateSpecializationDecl &S) {
  if (S.hasAttr<PreferredNameAttr>() ||
      S.getSpecializationKind() == TSK_ExplicitSpecialization ||
      S.getTemplateArgsAsWritten() != nullptr) {
    return 1;
  }
  return specLowerBound(S.getTemplateArgs().asArray(),
                        S.getSpecializedTemplate()->getTemplateParameters());
}

template <class ATDWriter>
std::string NamePrinter<ATDWriter>::anonymousNamespaceName(
    const NamespaceDecl &ND) {
  PresumedLoc PLoc = SM.getPresumedLoc(ND.getLocation());
  std::string file = "invalid_loc";
  if (PLoc.isValid()) {
    file = PLoc.getFilename();
  }
  return "anonymous_namespace_" + file;
}

inline bool isInternalLinkage(Linkage L) {
  return L == Linkage::Internal || L == Linkage::UniqueExternal;
}

// Clang gives a specialization the linkage of its template and arguments. An
// argument that is, or names, an entity of an anonymous namespace or of static
// storage (a type, function or template of an anonymous namespace, a static
// function) makes the list print the same in another unit that instantiates the
// template on its own entity of the same name, with the same mangled name. Only
// such positive evidence gives the list a unit digest. A lambda, internal when
// its function is not inline, is printed with its location; a type local to a
// function of external linkage has its own mangled name; a template that is
// itself internal already carries the unit in its scope: their lists keep their
// names.
template <class ATDWriter>
bool NamePrinter<ATDWriter>::isUnitLocal(
    const NamedDecl &D, const ArrayRef<TemplateArgument> Args) {
  const TemplateDecl *Template = nullptr;
  if (const auto *FD = dyn_cast<FunctionDecl>(&D)) {
    Template = FD->getPrimaryTemplate();
  } else if (const auto *S = dyn_cast<ClassTemplateSpecializationDecl>(&D)) {
    if (!isa<ClassTemplatePartialSpecializationDecl>(S)) {
      Template = S->getSpecializedTemplate();
    }
  }
  return Template != nullptr && Template->isExternallyVisible() &&
         isInternalLinkage(D.getLinkageInternal()) &&
         llvm::any_of(Args, [this](const TemplateArgument &A) {
           return namesUnitEntity(A);
         });
}

template <class ATDWriter>
bool NamePrinter<ATDWriter>::namesUnitEntity(const TemplateArgument &A) {
  switch (A.getKind()) {
  case TemplateArgument::Type:
    return typeNamesUnitEntity(A.getAsType());
  case TemplateArgument::Declaration:
    return declNamesUnitEntity(A.getAsDecl());
  case TemplateArgument::NullPtr:
    return typeNamesUnitEntity(A.getNullPtrType());
  case TemplateArgument::Integral:
    return typeNamesUnitEntity(A.getIntegralType());
  case TemplateArgument::StructuralValue:
    return typeNamesUnitEntity(A.getStructuralValueType()) ||
           valueNamesUnitEntity(A.getAsStructuralValue());
  case TemplateArgument::Template:
  case TemplateArgument::TemplateExpansion:
    return declNamesUnitEntity(
        A.getAsTemplateOrTemplatePattern().getAsTemplateDecl());
  case TemplateArgument::Pack:
    return llvm::any_of(A.pack_elements(), [this](const TemplateArgument &E) {
      return namesUnitEntity(E);
    });
  default:
    return false;
  }
}

// Memoized per canonical type: a type can be reached through many paths.
template <class ATDWriter>
bool NamePrinter<ATDWriter>::typeNamesUnitEntity(QualType T) {
  const Type *Ty = T.getCanonicalType().getTypePtr();
  if (!isInternalLinkage(Ty->getLinkage())) {
    return false;
  }
  auto Known = TypeNamesUnitEntity.find(Ty);
  if (Known != TypeNamesUnitEntity.end()) {
    return Known->second;
  }
  TypeNamesUnitEntity[Ty] = false;
  bool Names = false;
  if (const TagDecl *Tag = Ty->getAsTagDecl()) {
    Names = declNamesUnitEntity(Tag);
  } else if (const auto *P = dyn_cast<PointerType>(Ty)) {
    Names = typeNamesUnitEntity(P->getPointeeType());
  } else if (const auto *R = dyn_cast<ReferenceType>(Ty)) {
    Names = typeNamesUnitEntity(R->getPointeeType());
  } else if (const auto *M = dyn_cast<MemberPointerType>(Ty)) {
    Names = declNamesUnitEntity(M->getMostRecentCXXRecordDecl()) ||
            typeNamesUnitEntity(M->getPointeeType());
  } else if (const auto *Array = dyn_cast<ArrayType>(Ty)) {
    Names = typeNamesUnitEntity(Array->getElementType());
  } else if (const auto *F = dyn_cast<FunctionProtoType>(Ty)) {
    Names = typeNamesUnitEntity(F->getReturnType()) ||
            llvm::any_of(F->getParamTypes(),
                         [this](QualType P) { return typeNamesUnitEntity(P); });
  }
  TypeNamesUnitEntity[Ty] = Names;
  return Names;
}

template <class ATDWriter>
bool NamePrinter<ATDWriter>::valueNamesUnitEntity(const APValue &V) {
  if (V.isLValue()) {
    return declNamesUnitEntity(V.getLValueBase().dyn_cast<const ValueDecl *>());
  }
  if (V.isMemberPointer()) {
    return declNamesUnitEntity(V.getMemberPointerDecl());
  }
  if (V.isUnion()) {
    return V.getUnionField() != nullptr &&
           valueNamesUnitEntity(V.getUnionValue());
  }
  bool Names = false;
  if (V.isStruct()) {
    for (unsigned I = 0; I < V.getStructNumBases() && !Names; ++I) {
      Names = valueNamesUnitEntity(V.getStructBase(I));
    }
    for (unsigned I = 0; I < V.getStructNumFields() && !Names; ++I) {
      Names = valueNamesUnitEntity(V.getStructField(I));
    }
  } else if (V.isArray()) {
    for (unsigned I = 0; I < V.getArrayInitializedElts() && !Names; ++I) {
      Names = valueNamesUnitEntity(V.getArrayInitializedElt(I));
    }
    Names = Names ||
            (V.hasArrayFiller() && valueNamesUnitEntity(V.getArrayFiller()));
  }
  return Names;
}

// An entity of internal linkage at namespace scope is of an anonymous
// namespace, or static; a member or a local entity owes its linkage to its
// owner; a lambda and a specialization of an external template owe it to
// themselves and to their arguments. Memoized per declaration.
template <class ATDWriter>
bool NamePrinter<ATDWriter>::declNamesUnitEntity(const Decl *D) {
  const auto *ND = D ? dyn_cast<NamedDecl>(D) : nullptr;
  if (ND == nullptr || !isInternalLinkage(ND->getLinkageInternal())) {
    return false;
  }
  auto Known = DeclNamesUnitEntity.find(ND);
  if (Known != DeclNamesUnitEntity.end()) {
    return Known->second;
  }
  DeclNamesUnitEntity[ND] = false;
  bool Names = false;
  const auto *Record = dyn_cast<CXXRecordDecl>(ND);
  if (Record != nullptr && Record->isLambda()) {
    Names = false;
  } else if (const auto *S = dyn_cast<ClassTemplateSpecializationDecl>(ND)) {
    Names = declNamesUnitEntity(S->getSpecializedTemplate()) ||
            llvm::any_of(S->getTemplateArgs().asArray(),
                         [this](const TemplateArgument &A) {
                           return namesUnitEntity(A);
                         });
  } else if (const auto *Object = dyn_cast<TemplateParamObjectDecl>(ND)) {
    // the object of a class type argument: by its type and its value
    Names = typeNamesUnitEntity(Object->getType()) ||
            valueNamesUnitEntity(Object->getValue());
  } else {
    const DeclContext *Owner = ND->getDeclContext()->getRedeclContext();
    Names = Owner->isFileContext() ||
            declNamesUnitEntity(Decl::castFromDeclContext(Owner));
  }
  DeclNamesUnitEntity[ND] = Names;
  return Names;
}

// The real path of the main file, so that every spelling of its path (from
// another directory, through a symbolic link) gives the same unit, relative
// to UnitRoot so that it does not depend on where the project is checked out.
template <class ATDWriter>
const std::string &NamePrinter<ATDWriter>::unitIdentity() {
  if (HasUnitIdentity) {
    return UnitIdentity;
  }
  HasUnitIdentity = true;
  FileManager &FM = SM.getFileManager();
  const FileID Main = SM.getMainFileID();
  StringRef Path;
  if (OptionalFileEntryRef File = SM.getFileEntryRefForID(Main)) {
    Path = FM.getCanonicalName(*File);
  } else {
    Path = SM.getBufferName(SM.getLocForStartOfFile(Main));
  }
  if (!UnitRoot.empty()) {
    if (OptionalDirectoryEntryRef Root = FM.getOptionalDirectoryRef(UnitRoot)) {
      const StringRef RootPath = FM.getCanonicalName(*Root);
      if (Path.size() > RootPath.size() + 1 && Path.starts_with(RootPath) &&
          llvm::sys::path::is_separator(Path[RootPath.size()])) {
        Path = Path.drop_front(RootPath.size() + 1);
      }
    }
  }
  UnitIdentity = Path.str();
  return UnitIdentity;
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
    OF.emitString(anonymousNamespaceName(*ND));
  } else {
    // for non-anonymous namespaces, fallback to normal behavior
    VisitNamedDecl(ND);
  }
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::writeTagName(llvm::raw_ostream &OS,
                                          const TagDecl &D) {
  writeTagBaseName(OS, D);
  if (const ClassTemplateSpecializationDecl *Spec =
          dyn_cast<ClassTemplateSpecializationDecl>(&D)) {
    printTemplateArgList(OS, D, Spec->getTemplateArgs().asArray());
  }
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::writeTagBaseName(llvm::raw_ostream &OS,
                                              const TagDecl &D) {
  // heavily inspired by clang's TypePrinter::printTag() function
  if (const IdentifierInfo *II = D.getIdentifier()) {
    OS << II->getName();
  } else if (TypedefNameDecl *Typedef = D.getTypedefNameForAnonDecl()) {
    OS << Typedef->getIdentifier()->getName();
  } else {
    if (isa<CXXRecordDecl>(D) && cast<CXXRecordDecl>(D).isLambda()) {
      OS << "lambda";
    } else {
      OS << "anonymous_" << D.getKindName();
    }
    PresumedLoc PLoc = SM.getPresumedLoc(D.getLocation());
    if (PLoc.isValid()) {
      OS << "_" << PLoc.getFilename() << ':' << PLoc.getLine() << ':'
         << PLoc.getColumn();
    }
  }
}

template <class ATDWriter>
void NamePrinter<ATDWriter>::VisitTagDecl(const TagDecl *D) {
  SmallString<64> Buf;
  llvm::raw_svector_ostream StrOS(Buf);
  writeTagName(StrOS, *D);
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
