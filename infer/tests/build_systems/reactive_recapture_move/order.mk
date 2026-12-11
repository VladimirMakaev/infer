# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Compile moving/owner.c and moving/destination.c, owner first (od) or destination first (do).
.PHONY: od do owner destination
od:
	$(MAKE) -f order.mk owner
	$(MAKE) -f order.mk destination
do:
	$(MAKE) -f order.mk destination
	$(MAKE) -f order.mk owner
owner:
	clang -c moving/owner.c -o /dev/null
destination:
	clang -c moving/destination.c -o /dev/null
