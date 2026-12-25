# value of the -base parameter
while [ $# -gt 0 ]; do
  if [ "$1" = "-base" ]; then b=$2; fi
  shift
done
