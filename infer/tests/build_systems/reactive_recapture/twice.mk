# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# One build that compiles twice.c twice, as the versions FIRST and then SECOND.
both:
	clang -c twice.c -o /dev/null -DVARIANT=$(FIRST)
	clang -c twice.c -o /dev/null -DVARIANT=$(SECOND)
