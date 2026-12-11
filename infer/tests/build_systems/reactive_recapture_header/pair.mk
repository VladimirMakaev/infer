# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Compile a.cpp as version A and b.cpp as version B of shared.h, a first (ab) or b first (ba).
.PHONY: ab ba a b
ab:
	$(MAKE) -f pair.mk a
	$(MAKE) -f pair.mk b
ba:
	$(MAKE) -f pair.mk b
	$(MAKE) -f pair.mk a
a:
	clang++ -std=c++17 -c a.cpp -o /dev/null -DVARIANT=$(A)
b:
	clang++ -std=c++17 -c b.cpp -o /dev/null -DVARIANT=$(B)
