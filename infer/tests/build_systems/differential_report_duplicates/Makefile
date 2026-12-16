# Copyright (c) Facebook, Inc. and its affiliates.
#
# This source code is licensed under the MIT license found in the
# LICENSE file in the root directory of this source tree.

# Duplicate reports in a differential: which one is kept, as seen through --skip-duplicated-types
# and --differential-filter-files. The reports to compare are given in current.json and
# previous.json.

TESTS_DIR = ../..

MODIFIED_FILES_FILE = filter_files.txt
DIFFERENTIAL_ARGS = --differential-filter-files $(MODIFIED_FILES_FILE)
SOURCES = current.json previous.json

include $(TESTS_DIR)/differential.make

INFERPRINT_ISSUES_FIELDS = "bug_type,file,procedure,line_offset,suppressed"

$(CURRENT_REPORT): current.json
	$(QUIET)$(MKDIR_P) $(CURRENT_DIR)
	$(QUIET)$(COPY) current.json $(CURRENT_REPORT)
	$(QUIET)echo '[]' > $(CURRENT_COSTS)

$(PREVIOUS_REPORT): previous.json
	$(QUIET)$(MKDIR_P) $(PREVIOUS_DIR)
	$(QUIET)$(COPY) previous.json $(PREVIOUS_REPORT)
	$(QUIET)echo '[]' > $(PREVIOUS_COSTS)
