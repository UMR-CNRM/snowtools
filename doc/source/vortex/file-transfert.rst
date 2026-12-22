.. _vortex-file-transfer:

File transfers with Vortex at MF
--------------------------------

The Vortex tool allows to transfer files between PC, servers and archives in a transparent and optimal way (see https://vortex-nwp.readthedocs.io/en/latest/tutorial/fetch.html for more information). Some additional configurations are needed to allow file transfer transparently (basically, the automatic tranfer tool need to know your password to authenticate you correctly).

.. note::

   Do not forget to re-run these commands every time you change your password (as Météo-France asks you on a 6-month basis). Otherwise, the authentication for the transfer of outputs will fail.

Basic configuration on all machines (including HPC)
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

To allow vortex to fetch and put files from/to hendrix archive, you have to set the password to use in ``~/.netrc`` file. The ``~/.netrc`` file should contain a unique line like :

.. code-block::

   machine hendrix.meteo.fr login <yourusername> password <yourpassword>

The ``~/.netrc`` file should be readable only by you, so execute this command immediately after creating the file (if the permissions are not correct, the file transfer will crash) :

.. code-block:: bash

   chmod 600 .netrc

Additional config on HPC only
^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

An additional configuration is needed on HPC because file transfers are done with the FTServ tool rather than basic FTP (which use the ``~/.netrc``).

To allow Vortex to use the ftserv tool designed to transfer data between MF's servers, it is necessary to register your password by running the following command:

.. code-block:: bash

   ftmotpasse -h hendrix.meteo.fr -u <yourname>


In some *rare cases* (do not do it by default), you may need to to transfer data from HPC to an other server (typically sxcen). In that case run the same command for each server (example for sxcen) :

.. code-block:: bash

   ftmotpasse -h sxcen.cnrm.meteo.fr -u <yourname>
