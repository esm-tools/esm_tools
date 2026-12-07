"""
Helpers to run tasks in parallel (via threads or a dask cluster) within
``esm_runscripts``, e.g. file movements and file checksums.
"""

import concurrent.futures

import esm_parser
from dask import distributed as daskd
from loguru import logger

from .dask_cluster import DaskStatus, wait_for_dask_status


def get_parallel_client(config, parallel_mode, purpose):
    """
    Initialize the client used to submit tasks in parallel.

    - ``"dask"``: connect to the dask distributed cluster. Falls back to
      ``"threads"`` if the cluster is not available or when running on a login
      node.
    - ``"threads"``: create a thread pool with ``cores_per_node - 1`` threads
      (1/3 of ``cores_per_node`` on login nodes).
    - Anything else (e.g. ``False``): no parallelization, no client.

    Parameters
    ----------
    config : dict
        The experiment configuration
    parallel_mode : str or bool
        The requested parallelization mode (``"dask"``, ``"threads"`` or
        ``False``)
    purpose : str
        Short description of what the client is used for (only for logging)

    Returns
    -------
    client : dask.distributed.Client, concurrent.futures.ThreadPoolExecutor or None
        The client to submit the tasks to, ``None`` if no parallelization
    parallel_mode : str or bool
        The parallelization mode actually used, after possible fallbacks
    """
    if parallel_mode not in ["threads", "dask"]:
        return None, parallel_mode

    # Get the type of node (login_nodes vs other types)
    _, node = esm_parser.determine_computer_and_node_from_hostname()

    client = None
    # Dask should only run on compute nodes
    if parallel_mode == "dask" and node != "login_nodes":
        dask_config = config.get("dask", {})
        dask_scheduler_json = dask_config["scheduler_json"]
        client_timeout = dask_config.get("client_timeout", 0.01)
        timeout = dask_config.get("workers_timeout", 5)
        poll_interval = dask_config.get("poll_interval", 0.5)
        dask_cluster_status, n_workers = wait_for_dask_status(
            dask_scheduler_json,
            target_status=DaskStatus.RUNNING,
            timeout=timeout,
            poll_interval=poll_interval,
            description="Waiting for dask cluster to be running",
            client_timeout=client_timeout,
        )
        if n_workers > 0 and dask_cluster_status >= DaskStatus.RUNNING:
            logger.info(f"Using dask for parallel {purpose} with {n_workers} workers")
            client = daskd.Client(scheduler_file=dask_scheduler_json)
        else:
            parallel_mode = "threads"
            logger.warning(
                "Dask workers not available. Defaulting to threads parallelization "
                "in one single node"
            )
    elif parallel_mode == "dask" and node == "login_nodes":
        logger.debug("Running from the login node, using threads instead of dask")
        parallel_mode = "threads"

    if parallel_mode == "threads":
        number_of_threads = (
            config["computer"]
            .get("partitions", {})
            .get("compute", {})
            .get("cores_per_node", 2)
        )
        # For login nodes take only 1/3 of the possible threads
        if node == "login_nodes":
            number_of_threads = number_of_threads // 3
        else:
            number_of_threads = number_of_threads - 1
        number_of_threads = max(number_of_threads, 1)

        client = concurrent.futures.ThreadPoolExecutor(number_of_threads)
        logger.info(f"Using {number_of_threads} threads for parallel {purpose}")

    return client, parallel_mode


def close_parallel_client(client, parallel_mode):
    """
    Release the client returned by ``get_parallel_client`` once all its tasks are
    done.

    .. warning::
       For dask, only the connection to the scheduler is closed
       (``Client.close()``), so that the cluster stays alive for the next actions
       of this allocation. Do **not** use ``Client.shutdown()`` here, as that
       terminates the scheduler and all the workers (see
       ``dask_cluster.shutdown_dask_cluster``).

    Parameters
    ----------
    client : dask.distributed.Client, concurrent.futures.ThreadPoolExecutor or None
        The client returned by ``get_parallel_client``
    parallel_mode : str or bool
        The parallelization mode returned by ``get_parallel_client``
    """
    if client is None:
        return
    if parallel_mode == "threads":
        client.shutdown(wait=True)
    elif parallel_mode == "dask":
        client.close()
