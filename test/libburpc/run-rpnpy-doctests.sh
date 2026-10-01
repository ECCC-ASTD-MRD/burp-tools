
# NOTE: build dir must be passed in because we can't know where
# the user will put their build relative to this file.
build_dir=$1
if ! [[ -d ${build_dir} ]] ; then
    echo "ERROR: The first argument must be a build directory that exists"
    exit 1
fi
. r.load.dot rpn/code-tools/latest/env/inteloneapi-2025.1.0 ; \

repo_root=$(cd -P $(dirname $0)/../.. && pwd)

export CMCCONST=/home/smco502/datafiles/constants
export ATM_MODEL_DFILES=/fs/ssm/eccc/mrd/rpn/MIG/GEM/d/gem-data/gem-data_4.2.0/gem-data_4.2.0_all/share/data/dfiles
. r.load.dot /home/phc001/site7/MIG/ENV/rpnpy/4.3.0

# TODO(don't use a thing form Phil's files) tdpack also uses rpnpy.librmn so
. ssmuse-sh -x /home/phc001/Repositories/gitlab.science.gc.ca/RPN-SI/librmn-rpnpy/localinstall # The one that has rpnpy_librmn_impl

# Make the files available as a package
export PYTHONPATH=${repo_root}/src/libburpc/python:$PYTHONPATH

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

exit $had_failures

