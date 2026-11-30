# R with the test dependencies, for a machine without R.
# The base image is R 4.6.2.
#
# Build:  docker build -t tidystudy-r-dev dev
# Test:   docker run --rm -v "${PWD}:/pkg" tidystudy-r-dev Rscript -e "testthat::test_local()"
# Check:  docker run --rm -v "${PWD}:/pkg" tidystudy-r-dev bash dev/check.sh
FROM rocker/r-ver@sha256:b344cf44c8cfb787d9e091cb88a9694fbc771e7600edaa7b545030babfc05bf3

RUN install2.r --error testthat jsonlite pkgload openssl

WORKDIR /pkg
