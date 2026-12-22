# -*- coding: utf-8 -*-

import os

SNOWTOOLS_DATA = os.path.dirname(os.path.realpath(__file__))
"""
Path to this folder (DATA). Resolving symbolink links (realpath) is necessary for git info retrieval.
"""

SNOWTOOLS_DIR = os.path.dirname(SNOWTOOLS_DATA)
"""
The path to snowtools directory for reference of several resources accessed by the code.
"""

SNOWTOOLS_CEN = os.path.dirname(SNOWTOOLS_DIR)
"""
Path to git repository base (folder in which snowtools folder is present)
"""

TESTBASE_DIR = os.getenv("SNOWTOOLS_TESTBASE", "/rd/cenfic3/cenmod/home/viallonl/testbase")
"""
Path to the testbase on cenfic3 or specified by SNOWTOOLS_TESTBASE environment variable
"""

DIRDATAPGD = '/rd/cenfic3/cenmod/simul_surfex_rech/lafaysse/FILES_PGD'
"""
PGD files at CEN
"""

DIRDATADEM = '/rd/cenfic3/cenmod/dem_cen/definitive/'
"""
Path to the 30m and 250m Digital Elevation Model folders on cenfic3
"""

REANALYSIS_DIR = '/rd/cenfic3/cenmod/era40/vortex/s2m/postes/reanalysis/pro'
"""
Path to S2M reanalysis at stations.
"""

LUSTRE_NOSAVE_DIR = '/cnrm/mrns/users/NO_SAVE'

INTERPOL_BIN_CEN = '/rd/cenfic3/cenmod/home/lafaysse/common/interpolation/interpol'
"""Common binary for interpolation (at CEN only)"""

AT_CEN = os.path.isdir('/rd/cenfic3/cenmod/home/viallonl/testbase')
"""A variable to guess if we are on wired network at CEN"""

AT_CNRM = os.path.isdir('/cnrm/cen/users/NO_SAVE')
"""A variable to guess if we are on wired network at CNRM"""

try:
    LUSTRE_NOSAVE_USER_DIR = os.path.join('/cnrm/mrns/users/NO_SAVE', os.getlogin())
except OSError:
    # os.getlogin not defined in a vortex job but we don't care because this variable is for sxcen.
    LUSTRE_NOSAVE_USER_DIR = None

if os.path.isdir('/rd/cenfic3/cenmod/home/radanovicss/CartopyData'):
    CARTOPY_DIR = '/rd/cenfic3/cenmod/home/radanovicss/CartopyData'
elif LUSTRE_NOSAVE_USER_DIR is not None and os.path.isdir(os.path.join(LUSTRE_NOSAVE_USER_DIR, 'CartopyData')):
    CARTOPY_DIR = os.path.join(LUSTRE_NOSAVE_USER_DIR, 'CartopyData')  # for sxcen
else:
    CARTOPY_DIR = None
