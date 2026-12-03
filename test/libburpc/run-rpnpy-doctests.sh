#!/usr/bin/env bash

# NOTE: build dir must be passed in because we can't know where
# the user will put their build relative to this file.
build_dir=$1
if ! [[ -d ${build_dir} ]] ; then
    echo "ERROR: The first argument must be a build directory that exists"
    exit 1
fi

repo_root=$(cd -P $(dirname $0)/../.. && pwd)

export CMCCONST=/home/smco502/datafiles/constants
export ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles

. r.load.dot /home/sici000/ords/ci_bootstrap/rpnpy/3.0.0

# Make the files available as a package
export PYTHONPATH=${repo_root}/src/libburpc/python:$PYTHONPATH

# Create link if necessary
# The python code relies on libburp_c_shared.so but this file is only created
# in the build directory when `make install` is run.  It won't be there after
# a fresh build.  If it is not there we create it here and delete it after
# running the tests so as not to interfere with install code
# TODO: We should make the rpnpy code load libburpc.so directly and this
# patch would not be necessary
created_link=false
if ! [[ -e ${build_dir}/src/libburpc/libburp_c_shared.so ]] ; then
    ln -sfv libburpc.so ${build_dir}/src/libburpc/libburp_c_shared.so
    created_link=true
fi

ln -s ${build_dir}
export LD_LIBRARY_PATH=${build_dir}/src/libburpc${LD_LIBRARY_PATH:+:${LD_LIBRARY_PATH}}
printf "LD_LIBRARY_PATH: ${LD_LIBRARY_PATH}\n"

rpnpy_burpc_impl_dir=${repo_root}/src/libburpc/python/rpnpy_burpc_impl

had_failures=0
for f in __init__.py base.py brpobj.py const.py proto.py ; do # brpobj.py const.py proto.py ; do
    file=${rpnpy_burpc_impl_dir}/${f}
    printf "Running doctests from ${f}"
    if python3 ${file} ; then
        printf "\e[1;32m ... success\e[0m\n"
    else
        printf "\e[1;31m $f: ... failure\e[0m\n"
        had_failures=1
    fi
done

# TODO: I'm not sure deleting at the end is necessary but I want to be sure
# that this test does not interfere with anything else.
if ${created_link} ; then
    rm ${build_dir}/src/libburpc/libburp_c_shared.so
fi

exit $had_failures

