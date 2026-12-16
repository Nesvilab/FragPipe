# Running FragPipe on a remote Linux server with X forwarding

With X forwarding, FragPipe runs on a remote Linux server, and its window shows on your own Windows or Mac computer. This page shows how to set up the server and your computer for it.
To run FragPipe on a server without a window, use headless mode instead, as described in [Running FragPipe on Linux](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#run-fragpipe-from-the-command-line).

*Disclaimer: different Linux distributions have different ways to install and set up X forwarding, so the instructions below may need to be modified for a particular system.*

## Set up the Linux server
1. Install FragPipe on the server, as described in [Setting up FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_fragpipe.html#install-fragpipe-on-linux). Install a full Java runtime: "headless" Java packages, such as `openjdk-17-jre-headless` on Debian and Ubuntu, cannot show windows. See also the [requirements](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#requirements) of FragPipe on Linux.
2. The server needs the X Window System packages. Different distributions have different ways to install them. For example, on Ubuntu:
   ```shell
   sudo apt-get update
   sudo apt-get upgrade
   sudo apt-get install xorg openbox
   ```
3. Open `/etc/ssh/sshd_config` (this needs root permission), and set:
   ```shell
   X11Forwarding yes
   X11DisplayOffset 10
   ```
4. Restart the SSH daemon with `sudo service sshd restart`.

## Set up a Windows computer
1. Download [PuTTY](https://www.chiark.greenend.org.uk/~sgtatham/putty/latest.html) and install it.
2. Download [Xming](https://sourceforge.net/projects/xming/files/) and install it. The installer, `Xming-6-9-0-31-setup.exe`, is in the `Xming` folder of the download page: the page's *Download Latest Version* button downloads fonts, not Xming.
3. Make sure that Xming is running in the background. Start it by clicking **Xming** in the Start menu:

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/xming.jpg" width="200">

4. Open PuTTY, fill in **Host Name (or IP address)** and **Saved Sessions**, and click **Save**.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/putty1.jpg" width="400">

5. In the **Category** tree, click **SSH**, then **X11**, and check **Enable X11 forwarding**.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/putty2.jpg" width="400">

6. (Optional) If you log in with a private key, click **SSH**, then **Auth**, and enter the path of your key file in **Private key file for authentication**. In recent versions of PuTTY, this box is under **Auth** > **Credentials**.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/putty3.jpg" width="400">

7. Go back to **Session** and click **Save** again to save your settings.

   <img src="https://raw.githubusercontent.com/Nesvilab/FragPipe/gh-pages/images/putty4.jpg" width="400">

8. Click **Open**, and log in to the server with your user name and password (or private key).
9. [Start FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html#start-fragpipe).

## Set up a Mac
1. Download [XQuartz](https://www.xquartz.org/) and install it.
2. Start XQuartz from **Applications > Utilities > XQuartz.app**.
3. Right-click the XQuartz icon in the Dock and select **Applications > Terminal**.
4. In the xterm window that opens, log in to the server (replace `username` and `ip-address` with your user name and the server's address):
   ```shell
   ssh -X username@ip-address
   ```
5. [Start FragPipe](https://fragpipe.nesvilab.org/docs/tutorial_setup_x_forwarding.html#start-fragpipe).

## Start FragPipe
In the SSH session, start FragPipe with the `fragpipe` launcher in the `bin` folder of the FragPipe installation. For example, if FragPipe was unzipped in your home folder:
```shell
~/fragpipe-25.0/bin/fragpipe
```

The FragPipe window opens on your computer, but FragPipe runs on the server: the spectral files, the FASTA file, and the output folder you choose are on the server.

FragPipe, like other programs started in an SSH session, stops when the session ends, for example when the connection is lost. For long analyses, consider running FragPipe in headless mode instead (see [Run FragPipe on a remote server](https://fragpipe.nesvilab.org/docs/tutorial_linux.html#run-fragpipe-on-a-remote-server)).
