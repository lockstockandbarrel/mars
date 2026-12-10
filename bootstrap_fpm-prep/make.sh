#!/bin/bash
exec 2>&1
gcc -c fpm_environment.c fpm_os.c isatty.c iscygpty.c mtime.c filesystem_utilities.c
gfortran standalone.F90 *.o -o fpm-prep
exit
