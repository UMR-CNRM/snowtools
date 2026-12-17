# -*- coding: utf-8 -*-
"""
Test the "CalculateDelaunayCoeffs" unit task.
"""

from mkjob.nodes import Driver
from vortex_cen.tasks.regrid.interpol import CalculateDelaunayCoeffs

def setup(t, **kw):
    return Driver(
        tag="bilinear_job",
        ticket=t,
        nodes=[
            CalculateDelaunayCoeffs(tag="delaunay", ticket=t, **kw),
        ],
        options=kw,
    )
