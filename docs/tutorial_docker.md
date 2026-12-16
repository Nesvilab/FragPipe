# Running FragPipe with Docker or Singularity

FragPipe can run in a container on a Linux server or a computing cluster, with Docker, Singularity, or Apptainer. Since FragPipe 25.0, FragPipe is downloaded from [https://fragpipe.info/fragpipe/](https://fragpipe.info/fragpipe/) after registration, and its image is not published on Docker Hub. Users build the image from the [Dockerfile](https://github.com/Nesvilab/FragPipe/blob/master/Dockerfile) in the FragPipe repository and the Linux zip they downloaded. The image has Ubuntu, Java 17, the .NET 6 runtime (which O-Pair needs), and the Linux version of FragPipe in `/fragpipe_bin`. The images of FragPipe 24.0 and earlier remain on Docker Hub as [fcyucn/fragpipe](https://hub.docker.com/r/fcyucn/fragpipe), tagged with their version number (e.g., `fcyucn/fragpipe:24.0`).

In a container, FragPipe runs from the command line, in headless mode. Make the workflow and manifest files of the analysis first, in the FragPipe window on any computer, as described in [Running FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html).

> **What's new in FragPipe 25.0** (for users of earlier versions)
>
> * **No image on Docker Hub.** Build the image from the Dockerfile and the Linux zip, as described in [Build the image](#build-the-image). `docker pull fcyucn/fragpipe` still pulls FragPipe 24.0.
> * **No tool options.** The tools come with FragPipe, so the `--config-tools-folder`, `--config-diann`, and `--config-python` options are no longer needed. `--config-tools-folder` is ignored, and the other two are gone: a command that still has them stops with *Cannot recognize the argument*.

## Build the image
The image is built with Docker, also for Singularity and Apptainer users.

1. Install Docker (version 23 or later, which builds with BuildKit by default).
2. Download `FragPipe-25.0-linux.zip` from [https://fragpipe.info/fragpipe/](https://fragpipe.info/fragpipe/) and the [Dockerfile](https://raw.githubusercontent.com/Nesvilab/FragPipe/master/Dockerfile). Put both files in an empty folder.
3. Build the image in that folder:
   ```
   docker build -t fragpipe:25.0 .
   ```
   For another version, give its number with `--build-arg`. For example, `docker build --build-arg FRAGPIPE_VERSION=25.1 -t fragpipe:25.1 .` builds the image from `FragPipe-25.1-linux.zip`.

## Docker
1. Start a container with a shell, and make the folder that holds your data available in it:
   ```
   docker run -it -v <host directory>:<container directory> fragpipe:25.0 /bin/bash
   ```
   `<host directory>` is a folder on your computer, and `<container directory>` is where it appears in the container. For example, `-v /storage:/storage` makes `/storage` available in the container under the same path.
2. FragPipe is in `/fragpipe_bin`, in a folder named after its version (`ls /fragpipe_bin` shows it). For FragPipe 25.0:
   ```
   cd /fragpipe_bin/fragpipe-25.0/fragpipe-25.0/bin
   ./fragpipe --help
   ```
3. Run the analysis as described in [Running FragPipe from the command line](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#run-fragpipe-from-the-command-line), for example:
   ```
   ./fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --threads 32 --ram 120
   ```

The image does not start any program by itself, so FragPipe can also be run without a shell, by giving its command to `docker run`:

```
docker run --rm -v /storage:/storage fragpipe:25.0 /fragpipe_bin/fragpipe-25.0/fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --threads 32 --ram 120
```

## Singularity and Apptainer
On computing clusters, where Docker is often not available, the same image can be run with Singularity or Apptainer:

1. Install Singularity.
2. On the computer where the image was built, save the image to a file, and copy the file to the cluster:
   ```
   docker save -o fragpipe-25.0.tar fragpipe:25.0
   ```
3. On the cluster, convert the file to a Singularity image, `fragpipe-25.0.sif`:
   ```
   singularity build fragpipe-25.0.sif docker-archive://fragpipe-25.0.tar
   ```
4. Start a shell in the image, with the folder that holds your data bound to the same path (here `/storage`):
   ```
   singularity shell --compat --bind /storage:/storage fragpipe-25.0.sif /bin/bash
   ```
5. FragPipe is in `/fragpipe_bin`, as in the Docker image:
   ```
   cd /fragpipe_bin/fragpipe-25.0/fragpipe-25.0/bin
   ./fragpipe --help
   ```

To run FragPipe without a shell, for example in the script of a cluster job, use `singularity exec` with the same options:

```
singularity exec --compat --bind /storage:/storage fragpipe-25.0.sif /fragpipe_bin/fragpipe-25.0/fragpipe-25.0/bin/fragpipe --headless --workflow /storage/project/lfq.workflow --manifest /storage/project/lfq.fp-manifest --workdir /storage/project/results --threads 32 --ram 120
```

If you use Apptainer, replace `singularity` with `apptainer` in the commands.

## Paths in the container
FragPipe in a container sees only the folders that are mounted (`-v`) or bound (`--bind`) into it, under their paths in the container. All the paths of the analysis must be paths in the container: the spectral files in the manifest file, the database (`database.db-path`) in the workflow file, and the files and folder given with `--workflow`, `--manifest`, and `--workdir`. The simplest is to mount each folder under the same path as outside the container, as `/storage:/storage` does above, so that the workflow and manifest files made outside the container work unchanged (see [Edit the workflow file](https://fragpipe.nesvilab.org/docs/tutorial_headless.html#edit-the-workflow-file)).

Write the results to a mounted folder as well: files written anywhere else in the container are lost when the container is removed.
