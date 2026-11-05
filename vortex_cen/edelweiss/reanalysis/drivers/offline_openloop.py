# -*- coding:Utf-8 -*-

from mkjob.nodes import Driver

from vortex_cen.tasks.surfex.offline import OfflineOpenloop
from vortex_cen.tasks.surfex.pgd import FetchPgdFileOrCrash
from vortex_cen.tasks.surfex.prep import FetchPrepFileOrCrashOpenloop


def setup(t, **kw):
    return Driver(
        tag="offline_openloop",
        ticket=t,
        nodes=[
            FetchPgdFileOrCrash(tag="fetch_pgd", ticket=t, **kw),
            FetchPrepFileOrCrashOpenloop(tag="fetch_prep_file_openloop", ticket=t, **kw),
            OfflineOpenloop(tag="offline_openloop", ticket=t, **kw),
        ],
        options=kw,
    )


