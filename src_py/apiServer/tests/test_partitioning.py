################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Unit tests of partitioning.py (pure numpy - no pandas, no apiServer runtime).
"""

import numpy as np
import pytest

from partitioning import (PartitioningConfig, resolve_phase_partitioning, extract_class_labels, label_histogram,
                          contiguous_indices, phase_rows_pool, partition_iid, partition_dirichlet, partition_shards,
                          partition_indices, PARTITION_METHOD_CONTIGUOUS, PARTITION_METHOD_IID,
                          PARTITION_METHOD_DIRICHLET, PARTITION_METHOD_SHARDS)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------
def make_balanced_labels(num_classes: int, per_class: int, seed: int = 0):
    """Shuffled balanced class labels and the matching row indices (offset to catch index/position bugs)"""
    labels = np.repeat(np.arange(num_classes), per_class)
    labels = labels[np.random.default_rng(seed).permutation(len(labels))]
    indices = np.arange(len(labels)) + 1000
    return indices, labels


def labels_of(part, indices, labels):
    position = {index: pos for pos, index in enumerate(indices.tolist())}
    return labels[[position[index] for index in part.tolist()]]


def assert_exact_cover(parts, indices):
    """union == all rows and the parts are pairwise disjoint"""
    concatenated = np.concatenate(parts)
    assert len(concatenated) == len(indices), "parts are not disjoint or rows are missing"
    assert np.array_equal(np.sort(concatenated), np.sort(indices))


def run_method(method, indices, labels, num_sources, seed, **kwargs):
    config = PartitioningConfig.from_dict(dict(method=method, seed=seed, **kwargs))
    parts, _ = partition_indices(indices, num_sources, config, labels)
    return parts


ALL_SHUFFLING_METHODS = [PARTITION_METHOD_IID, PARTITION_METHOD_DIRICHLET, PARTITION_METHOD_SHARDS]


# ---------------------------------------------------------------------------
# Coverage, disjointness and determinism
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("method", ALL_SHUFFLING_METHODS + [PARTITION_METHOD_CONTIGUOUS])
@pytest.mark.parametrize("num_sources", [1, 3, 4, 7])
def test_partition_covers_all_rows_disjointly(method, num_sources):
    indices, labels = make_balanced_labels(10, 97)
    parts = run_method(method, indices, labels, num_sources, seed=7)
    assert len(parts) == num_sources
    assert_exact_cover(parts, indices)


@pytest.mark.parametrize("method", ALL_SHUFFLING_METHODS)
def test_same_seed_is_deterministic(method):
    indices, labels = make_balanced_labels(10, 100)
    parts_a = run_method(method, indices, labels, 4, seed=11)
    parts_b = run_method(method, indices, labels, 4, seed=11)
    for part_a, part_b in zip(parts_a, parts_b):
        assert np.array_equal(part_a, part_b)


@pytest.mark.parametrize("method", ALL_SHUFFLING_METHODS)
def test_different_seeds_differ(method):
    indices, labels = make_balanced_labels(10, 100)
    parts_a = run_method(method, indices, labels, 4, seed=1)
    parts_b = run_method(method, indices, labels, 4, seed=2)
    assert any(not np.array_equal(part_a, part_b) for part_a, part_b in zip(parts_a, parts_b))


def test_iid_is_even():
    indices = np.arange(1003)
    parts = partition_iid(indices, 4, np.random.default_rng(3))
    sizes = sorted(len(part) for part in parts)
    assert sizes[-1] - sizes[0] <= 1
    assert_exact_cover(parts, indices)


def test_missing_seed_is_recorded_for_reproducibility():
    config = PartitioningConfig.from_dict({"method": "iid"})
    assert isinstance(config.seed, int)
    indices = np.arange(100)
    parts_a, _ = partition_indices(indices, 3, config)
    parts_b, _ = partition_indices(indices, 3, PartitioningConfig.from_dict(config.to_dict()))
    for part_a, part_b in zip(parts_a, parts_b):
        assert np.array_equal(part_a, part_b)


# ---------------------------------------------------------------------------
# Dirichlet
# ---------------------------------------------------------------------------
def class_proportions(part_labels, num_classes):
    return np.bincount(part_labels, minlength=num_classes) / max(len(part_labels), 1)


def test_dirichlet_large_alpha_is_close_to_iid():
    num_classes, num_sources = 10, 4
    indices, labels = make_balanced_labels(num_classes, 1000)
    global_proportions = class_proportions(labels, num_classes)
    parts = partition_dirichlet(indices, labels, num_sources, alpha=1e5, rng=np.random.default_rng(5))
    assert_exact_cover(parts, indices)
    for part in parts:
        proportions = class_proportions(labels_of(part, indices, labels), num_classes)
        assert np.max(np.abs(proportions - global_proportions)) < 0.02
        assert abs(len(part) - len(indices) / num_sources) < 0.05 * len(indices) / num_sources


def test_dirichlet_small_alpha_is_strongly_skewed():
    num_classes, num_sources = 10, 5
    indices, labels = make_balanced_labels(num_classes, 500)
    global_proportions = class_proportions(labels, num_classes)
    parts = partition_dirichlet(indices, labels, num_sources, alpha=0.05, rng=np.random.default_rng(9))
    assert_exact_cover(parts, indices)
    total_variation = []
    dominant_share = []
    for part in parts:
        proportions = class_proportions(labels_of(part, indices, labels), num_classes)
        total_variation.append(0.5 * np.abs(proportions - global_proportions).sum())
        dominant_share.append(proportions.max())
    assert np.mean(total_variation) > 0.5
    assert np.mean(dominant_share) > 0.4


def test_dirichlet_gives_every_source_minimum_samples():
    indices, labels = make_balanced_labels(3, 100)
    for seed in range(20):
        parts = partition_dirichlet(indices, labels, 8, alpha=0.01, rng=np.random.default_rng(seed), min_samples_per_source=10)
        assert_exact_cover(parts, indices)
        assert min(len(part) for part in parts) >= 10


def test_dirichlet_minimum_capped_by_available_rows():
    indices, labels = make_balanced_labels(2, 5)  # 10 rows, 4 sources, ask for 50 each -> 2 each
    parts = partition_dirichlet(indices, labels, 4, alpha=0.01, rng=np.random.default_rng(0), min_samples_per_source=50)
    assert_exact_cover(parts, indices)
    assert min(len(part) for part in parts) >= 2


# ---------------------------------------------------------------------------
# Shards
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("seed", [0, 1, 2, 3])
def test_shards_gives_each_source_shards_per_source_label_groups(seed):
    num_sources, shards_per_source = 5, 2
    num_classes = num_sources * shards_per_source
    indices, labels = make_balanced_labels(num_classes, 100)
    parts = partition_shards(indices, labels, num_sources, shards_per_source, np.random.default_rng(seed))
    assert_exact_cover(parts, indices)
    for part in parts:
        assert len(part) == 200
        assert len(np.unique(labels_of(part, indices, labels))) == shards_per_source


def test_shards_with_many_classes_limits_label_diversity():
    num_sources, shards_per_source = 4, 2
    indices, labels = make_balanced_labels(10, 200)
    parts = partition_shards(indices, labels, num_sources, shards_per_source, np.random.default_rng(4))
    assert_exact_cover(parts, indices)
    # a shard of a label-sorted array spans at most ceil(shard size / class size) + 1 labels
    for part in parts:
        assert len(np.unique(labels_of(part, indices, labels))) <= 2 * shards_per_source


# ---------------------------------------------------------------------------
# Contiguous (legacy) split
# ---------------------------------------------------------------------------
@pytest.mark.parametrize("start,num,total", [(0, 50, 100), (30, 50, 100), (80, 50, 100), (100, 10, 100), (0, 0, 10)])
def test_contiguous_equals_old_slicing(start, num, total):
    old_split = list(range(total))[start:start + num]  # what df[start:start + num] selects
    assert contiguous_indices(start, num, total).tolist() == old_split


def test_phase_pool_is_union_of_source_ranges():
    pool = phase_rows_pool([(0, 30), (20, 30), (100, 10), (195, 10)], total_rows=200)
    expected = sorted(set(range(0, 50)) | set(range(100, 110)) | set(range(195, 200)))
    assert pool.tolist() == expected


def test_contiguous_config_is_default():
    assert PartitioningConfig.from_dict(None).is_contiguous()
    assert PartitioningConfig.from_dict({}).is_contiguous()
    assert PartitioningConfig.from_dict({}).seed is None


# ---------------------------------------------------------------------------
# Labels and fallback
# ---------------------------------------------------------------------------
def test_extract_labels_one_hot_argmax():
    one_hot = np.eye(3)[[2, 0, 1, 1]]
    class_labels, _ = extract_class_labels(one_hot)
    assert class_labels.tolist() == [2, 0, 1, 1]


def test_extract_labels_integer_column():
    class_labels, _ = extract_class_labels(np.array([[1.0], [0.0], [3.0]]))
    assert class_labels.tolist() == [1, 0, 3]


def test_extract_labels_continuous_returns_none():
    assert extract_class_labels(np.array([[0.1], [2.5]]))[0] is None
    assert extract_class_labels(np.array([[0.1, 0.7], [2.5, 0.3]]))[0] is None
    assert extract_class_labels(np.array([[1.0], [0.0]]), experiment_type="regression")[0] is None


def test_label_based_methods_fall_back_to_iid_for_continuous_labels():
    warnings = []
    config = PartitioningConfig.from_dict({"method": "dirichlet", "seed": 3})
    indices = np.arange(100)
    parts, method_used = partition_indices(indices, 4, config, class_labels=None, logger=warnings.append)
    assert method_used == PARTITION_METHOD_IID
    assert len(warnings) == 1
    assert_exact_cover(parts, indices)


def test_label_histogram_with_names():
    histogram = label_histogram(np.array([0, 2, 2, 1, 2]), ["a", "b", "c"])
    assert histogram == {"a": 1, "b": 1, "c": 3}


# ---------------------------------------------------------------------------
# Config resolution (top-level vs phase)
# ---------------------------------------------------------------------------
def test_top_level_applies_to_training_only_by_default():
    top_level = {"method": "dirichlet", "alpha": 0.3, "seed": 1}
    assert resolve_phase_partitioning(top_level, None, "training").method == PARTITION_METHOD_DIRICHLET
    assert resolve_phase_partitioning(top_level, None, "prediction").is_contiguous()
    top_level_all = dict(top_level, apply_to="all")
    assert resolve_phase_partitioning(top_level_all, None, "prediction").method == PARTITION_METHOD_DIRICHLET


def test_phase_partitioning_overrides_top_level_fields():
    top_level = {"method": "dirichlet", "alpha": 0.3, "seed": 1}
    config = resolve_phase_partitioning(top_level, {"method": "shards", "shards_per_source": 3}, "prediction")
    assert config.method == PARTITION_METHOD_SHARDS
    assert config.shards_per_source == 3
    assert config.seed == 1
    assert resolve_phase_partitioning(top_level, {"method": "contiguous"}, "training").is_contiguous()
    assert resolve_phase_partitioning(None, None, "training").is_contiguous()


def test_invalid_config_is_rejected():
    with pytest.raises(AssertionError):
        PartitioningConfig.from_dict({"method": "random"})
    with pytest.raises(AssertionError):
        PartitioningConfig.from_dict({"method": "dirichlet", "alpha": 0})


def test_keep_order_sorts_each_source():
    indices, labels = make_balanced_labels(4, 50)
    parts = run_method("dirichlet", indices, labels, 3, seed=2, keep_order=True)
    for part in parts:
        assert np.array_equal(part, np.sort(part))
