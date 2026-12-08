"""Environment for the OIFS <-> ISM-mapper coupling.

Kept out of env_fesom.py: the SMB coupling is between OIFS and the ice sheet
and FESOM is not a party to it. It is spliced into the ice2fesom environment
only because the atmosphere<->ice weights are built from the same regenerated
A096 mask, in the same oasis_regen directory, in the same job. That mask moves
with the FESOM coastline, so the ice links cannot be generated separately or
they would be built against a stale atmosphere.
"""


def ismm_environment(config, environment_dict=None):
    """ISM-mapper variables for the OASIS regeneration.

    ``environment_dict`` is the caller's environment so far; used to rewrite
    OCP_TEMPLATE_CONFIG, which must point at a config carrying an ``ice:``
    section or ocp-tool writes no ice grid for the links to remap from.
    """
    general = config.get("general", {})
    fesom = config.get("fesom", {})
    ismm = config.get("ismm", {})

    if not general.get("smb_coupled", False):
        return {"SMB_COUPLED": 0}

    env = {
        "SMB_COUPLED": 1,
        "ISM_GRID": ismm.get("ice_grid", "ismp"),
        "ISM_PREFIX": ismm.get("ice_prefix", "antar"),
        # BILINEAR and CONSERV abort on a pole-centred grid, see
        # ocp_tool.oasis_weights.awiesm3_ismp_links.
        "ISM_REMAP_METHOD": ismm.get("ism_remap_method", "gauswgt"),
        # Further ISM-mapper regions (general.greenland_coupled): their grids
        # get the same three links plus grid -> RnfA for dEBM2's runoff, and
        # ice2fesom restages their chunk-tagged files ("prefix:couple_subdir").
        "ISM_EXTRA_GRIDS": "",
        "ISM_EXTRA_REGIONS": "",
    }
    greenland = bool(general.get("greenland_coupled", False))
    if greenland:
        env["ISM_EXTRA_GRIDS"] = ismm.get("grnl_grid", "ismg")
        env["ISM_EXTRA_REGIONS"] = (f"{ismm.get('grnl_prefix', 'grnl')}:"
                                    f"{ismm.get('grnl_couple_subdir', 'pism_nh')}")

    # The ice sheets' runoff on a land-only conservative map to the runoff
    # mapper (general.ism_runoff_conservative): which grid goes to which
    # runoff basin ("grid:basin[,basin]"), and the runoff map the mapper reads.
    # Antarctica is basin 66 (south of 60 S), Greenland basin 1.
    env["ISM_RUNOFF_CONSERVATIVE"] = int(bool(general.get("ism_runoff_conservative", False)))
    maps = [f"{ismm.get('ice_grid', 'ismp')}:{ismm.get('ism_runoff_basins', 66)}"]
    if greenland:
        maps.append(f"{ismm.get('grnl_grid', 'ismg')}:{ismm.get('grnl_runoff_basins', 1)}")
    env["ISM_RUNOFF_MAPS"] = " ".join(maps)
    env["RNFMAP_RUNOFF_MAPS"] = str(config.get("rnfmap", {}).get("input_sources", {})
                                    .get("runoff_maps", ""))

    # The template's ice: section lists the regions ocp-tool writes grids for:
    # *_ICE.yaml Antarctica, *_ICE_GRNL.yaml Antarctica and Greenland.
    if environment_dict and not fesom.get("ocp_template_config"):
        template = str(environment_dict.get("OCP_TEMPLATE_CONFIG", ""))
        if template.endswith(".yaml"):
            suffix = "_ICE_GRNL.yaml" if greenland else "_ICE.yaml"
            env["OCP_TEMPLATE_CONFIG"] = template[: -len(".yaml")] + suffix

    return env
