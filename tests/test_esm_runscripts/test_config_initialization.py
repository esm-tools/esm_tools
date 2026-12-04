from esm_runscripts.config_initialization import set_default_model_dirs


def _config(models, general_model_dir="/models/setup-1.0", **components):
    general = {"models": models}
    if general_model_dir:
        general["model_dir"] = general_model_dir
    config = {"general": general}
    for model in models:
        config[model] = {"version": "1.0", **components.get(model, {})}
    return config


def test_single_component_uses_general_model_dir():
    config = set_default_model_dirs(_config(["fesom"]))
    assert config["fesom"]["model_dir"] == "${general.model_dir}"
    assert "destination" not in config["fesom"]


def test_several_components_use_destination_subfolder():
    config = set_default_model_dirs(
        _config(["oifs", "fesom"], fesom={"destination": "fesom-2.6"})
    )
    assert "destination" not in config["oifs"]
    assert config["oifs"]["model_dir"] == "${general.model_dir}/oifs-${oifs.version}"
    assert config["fesom"]["destination"] == "fesom-2.6"
    assert config["fesom"]["model_dir"] == "${general.model_dir}/${fesom.destination}"


def test_existing_model_dir_wins():
    config = set_default_model_dirs(
        _config(["echam", "jsbach"], jsbach={"model_dir": "${echam.model_dir}"})
    )
    assert config["jsbach"]["model_dir"] == "${echam.model_dir}"
    assert "destination" not in config["jsbach"]


def test_nothing_set_without_general_model_dir():
    config = set_default_model_dirs(_config(["fesom"], general_model_dir=None))
    assert "model_dir" not in config["fesom"]
