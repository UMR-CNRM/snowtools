# -*- coding: utf-8 -*-
"""
regrid.py
---------

Algo components for re-griding and interpolation

.. inheritance-diagram:: vortex_cen.algo.regrid
    :top-classes: vortex.algo.components.AlgoComponent
    :private-bases:


"""

from vortex.algo.components import AlgoComponent
from snowtools.tools.regrid import compute_interpolation_params_epy
from bronx.fancies import loggers

logger = loggers.getLogger(__name__)


class CalculateDelaunayCoefficients(AlgoComponent):
    """
    Calculate Delaunay coefficients for bilinear interpolation between two grids.
    """

    _footprint = dict(
        attr=dict(
            kind=dict(
                values=["delaunay"]
            ),
            input_field=dict(
                info="name of the input field to extract the input geometry from. "
                     "Name passed to the epygram readfield method."
            ),
            local_name=dict(
                info="local file name of the coefficient output file. "
            )
        )
    )

    def execute(self, rh, opts):
        print("gridinput : ", self.context.sequence.effective_inputs(role="Gridinput"))
        input_grid_file = self.context.sequence.effective_inputs(role="Gridinput")
        print(input_grid_file[0].rh.container.filename)
        output_grid_file = self.context.sequence.effective_inputs(role="Gridout")
        compute_interpolation_params_epy(input_grid_file[0].rh.container.filename,
                                         output_grid_file[0].rh.container.filename,
                                         self.input_field, self.local_name)