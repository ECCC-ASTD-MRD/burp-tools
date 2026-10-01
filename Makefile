
.PHONY: version tests doctests unittests shtests

ifeq (,$(PYTHON))
   PYTHON = python
endif
PYTHONVERSION=py$(shell echo `$(PYTHON) -V 2>&1 | sed 's/python//i'`)

ROOT := $(PWD)
RPNPY_TESTLOGDIR := $(ROOT)/_testlog_/rpnpy/$(PYTHONVERSION)_v$(RPNPY_VERSION)
rpnpy = $(PWD)/src/libburpc/python/rpnpy
RPNPY_DOC_TESTS_FILES = $(wildcard $(rpnpy)/burpc/*.py) $(wildcard $(rpnpy)/lib/rpnpy/*.py) $(wildcard $(rpnpy)/lib/rpnpy/[a-z]*/*.py)
RPNPY_UNIT_TESTS_FILES = $(wildcard $(rpnpy)/share/tests/test_*.py)
RPNPY_SH_TESTS_FILES  = $(wildcard $(rpnpy)/share/tests/test_*.sh)
CMCCONST=/home/smco502/datafiles/constants
ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles
libdir=$(PWD)/build/src/libburpc/

# THESE TESTS PASS
# It seems like it is important to have the same librmn.so in the environment
# at runtime as the one libburpc was built with.  My attempts to explain it
# fall short of being strongly convincing although the fact that we rely on
# librmn in two ways
# - The python code in the tests uses functions from rpnpy.librmn which uses
#   librmn.so loaded with ctypes.CDLL.LoadLibrary('librmn.so').
# - The python code also calls functions from libburpc_shared.so which
#   loaded with ctypes.CDLL.LoadLibrary('libburpc_shared.so') which
#   has librmn.so in its LDD output.
# Probably something about that and the fnom global table is doing something
# weird.

version:
	./bin/.rpy.mk.version

tests: doctests

doctests:
	if [[ "x$(RPNPY_TESTLOGDIR)" != "x" ]] ; then \
		mkdir -p $(RPNPY_TESTLOGDIR) > /dev/null 2>&1 || true ; \
	fi ; \
	cd $(TMPDIR) ; \
	mkdir tmp 2>/dev/null || true ; \
	TestLogDir=$(RPNPY_TESTLOGDIR) ; \
	echo -e "\n======= PY-DocTest List ========\n" ; \
	for i in $(RPNPY_DOC_TESTS_FILES); do \
		$(PYTHON) $$i > $${TestLogDir:-.}/$${logname}.log 2> $${TestLogDir:-.}/$${logname}.err ;\
		logname=`echo $${i} | sed "s|$(rpnpy)||" | sed "s|/|_|g"` ; \
		if [[ x$${i##*/} != xall.py && x$${i##*/} != xproto*.py  && x$${i##*/} != xproto_burp.py ]] ; then \
			echo -e "\n==== PY-DocTest: " $$i "==== " $(PYTHONVERSION) " ====\n"; \
			. r.load.dot rpn/code-tools/latest/env/inteloneapi-2025.1.0 ; \
			. ssmuse-sh -d /home/phc001/site7/ssm/rpnpy-common_1.0.0_all ; \
			python3 -c "import rpnpy.version ; print(f'rpnpy.version.__VERSION__ = {rpnpy.version.__VERSION__}')" ;\
			. ssmuse-sh -x /home/phc001/tmp/librmn/localinstall ; \
			PYTHONPATH=/home/phc001/Repositories/gitlab.science.gc.ca/RPN-SI/librmn-rpnpy/localinstall/lib/python:$${PYTHONPATH} ; \
			LD_LIBRARY_PATH=$(libdir):$${LD_LIBRARY_PATH} CMCCONST=$(CMCCONST) ATM_MODEL_DFILES=$(ATM_MODEL_DFILES) PYTHONPATH=$(PWD)/src/libburpc/python:$${PYTHONPATH} $(PYTHON) $$i ;\
		fi ; \
	done ; \
	echo "==== Failures Summary ===="
	grep -R 'Test Failed' $${TestLogDir:-.}/


