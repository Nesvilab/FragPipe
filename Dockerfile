# Builds a Docker image of FragPipe for Linux. FragPipe 25.0 and later are downloaded from
# https://fragpipe.info/fragpipe/ after registration, not from GitHub. Download
# FragPipe-<version>-linux.zip there, put it beside this Dockerfile, and run
#   docker build -t fragpipe:25.0 .
# For another version, add --build-arg FRAGPIPE_VERSION=<version>. The build needs BuildKit,
# which Docker 23 and later use by default.
FROM ubuntu:24.04
USER root
ARG DEBIAN_FRONTEND=noninteractive

# update and upgrade packages
RUN apt-get -y update --fix-missing \
    && apt-get -y upgrade \
    && apt-get -y update \
    && apt-get -y autoremove

RUN apt install -y software-properties-common
RUN add-apt-repository ppa:dotnet/backports
RUN apt-get -y update

# install dependencies
RUN apt-get -y install \
    git \
    tar \
    unzip \
    wget \
    openjdk-17-jdk \
    vim \
    dotnet-runtime-6.0

# create a directory with 777 permission and set it to the work directory
RUN mkdir /fragpipe_bin
RUN chmod 777 /fragpipe_bin
WORKDIR /fragpipe_bin

# create directories
RUN mkdir tmp
RUN chmod 777 tmp

# install FragPipe from the Linux zip beside this Dockerfile. The zip is mounted for this step
# only, so it does not stay in the image.
ARG FRAGPIPE_VERSION=25.0
RUN --mount=type=bind,source=FragPipe-${FRAGPIPE_VERSION}-linux.zip,target=/tmp/fragpipe.zip \
    unzip /tmp/fragpipe.zip -d fragpipe-${FRAGPIPE_VERSION}
RUN chmod -R 777 /fragpipe_bin

# set environment variables
ENV JAVA_HOME=/usr/lib/jvm/java-17-openjdk-amd64/
RUN export JAVA_HOME
