"""
Differential Privacy DSL Implementation

This module provides the main DP_DSL class that students need to implement.
The noise generation methods are provided, but students must implement:
- Budget management
- Data transformations
- DP measurements
- Stability tracking

STUDENT TODO: Complete the implementation of the DP_DSL class.
"""

from typing import TypeVar, Callable, List, Tuple, Dict, Optional, Any
from collections import defaultdict
import numpy as np
import math

from core import Dataset, ConcreteDataset, DPResult, InsufficientBudget, InvalidParameter, Epsilon
from adult_dataset import Adult

T = TypeVar('T')
U = TypeVar('U')
K = TypeVar('K')


class DP_DSL:
    """Unified Differential Privacy DSL

    This class encapsulates privacy budget management, transformations, and measurements
    in a single interface for ease of use.

    STUDENT TODO: Complete the implementation of this class.

    Key concepts you need to implement:
    1. Budget Management: Track epsilon consumption and prevent overspending
    2. Transformations: Implement filter, map, union, intersect, group_by with proper stability tracking
    3. Measurements: Implement count and sum with proper noise addition
    4. Stability Tracking: Ensure transformations correctly update dataset stability
    """

    def __init__(self, budget: float):
        """Initialize DSL with privacy budget
        Args:
            budget: Total privacy budget available for this session
        """
        total_budget = budget

        if budget <= 0:
            raise InvalidParameter(f"budget must be positive, got {budget}")

        self._total_budget = total_budget
        self._used_budget = 0.0

        self._in_partition = False
        self._partition_epsilon = 0.0

    # ============================================================================
    # Budget Management Methods (STUDENT TODO)
    # ============================================================================

    def get_remaining_budget(self) -> float:
        """Get remaining privacy budget

        STUDENT TODO: Return the remaining budget (total - used)
        """
        return self._total_budget - self._used_budget

    def get_used_budget(self) -> float:
        """Get used privacy budget

        STUDENT TODO: Return the amount of budget that has been consumed
        """
        # TODO: Return used budget
        return self._used_budget
        

    def get_total_budget(self) -> float:
        """Get total privacy budget

        STUDENT TODO: Return the total budget allocated to this DSL instance
        """
        # TODO: Return total budget
        return self._total_budget

    def _consume_budget(self, epsilon: float) -> None:
        """Internal method to consume privacy budget

        Args:
            epsilon: Privacy parameter to spend

        Raises:
            InvalidParameter: If epsilon is not positive
            InsufficientBudget: If insufficient budget remains

        """
        # TODO: Implement budget consumption logic

        if epsilon <= 0:
            raise InvalidParameter("budget must be a finite positive number") 
            
        if self._in_partition:
            if epsilon > self._partition_epsilon:
                raise InsufficientBudget(epsilon, self._partition_epsilon)
            return
    
        if self._used_budget + epsilon  > self._total_budget:
            raise InsufficientBudget(epsilon, self.get_remaining_budget())

        self._used_budget  += epsilon


    # ============================================================================
    # Data Transformations (Budget-Free) - STUDENT TODO
    # ============================================================================

    def filter(self, predicate: Callable[[T], bool], dataset: Dataset[T]) -> Dataset[T]:
        """Filter dataset while preserving stability

        Args:
            predicate: Function to filter elements
            dataset: Input dataset

        Returns:
            Filtered dataset with same stability

        """
        # TODO: Implement filter transformation
        filtered_data = []
        for data in dataset._get_data():
            if predicate(data):
                filtered_data.append(data)

        return dataset._create_new(filtered_data, dataset.stability)
        

    def map(self, func: Callable[[T], U], dataset: Dataset[T]) -> Dataset[U]:
        """Map function over dataset while preserving stability

        Args:
            func: Function to apply to each element
            dataset: Input dataset

        Returns:
            Mapped dataset with same stability

        """
        # TODO: Implement map transformation
        mapped_data = []
        for data in dataset._get_data():
            mapped_data.append(func(data))

        return dataset._create_new(mapped_data, dataset.stability)

    def union(self, dataset1: Dataset[T], dataset2: Dataset[T]) -> Dataset[T]:
        """Union two datasets with stability amplification

        Args:
            dataset1: First dataset
            dataset2: Second dataset

        Returns:
            Combined dataset with amplified stability

        """
        # TODO: Implement union transformation
        combined_data = dataset1._get_data() + dataset2._get_data()
        new_stability = dataset1.stability + dataset2.stability
        
        return dataset1._create_new(combined_data, new_stability)

    def intersect(self, dataset1: Dataset[T], dataset2: Dataset[T]) -> Dataset[T]:
        """Intersect two datasets with stability amplification

        Args:
            dataset1: First dataset
            dataset2: Second dataset

        Returns:
            Intersection dataset with amplified stability

        STUDENT TODO: Implement intersection transformation.
        """
        # TODO: Implement intersect transformation
        counts2 = defaultdict(int)
        intersected_data = []
        for data in dataset1._get_data():
            counts2[data] += 1

        for data in dataset2._get_data():
            if counts2[data] > 0:
                intersected_data.append(data)
                counts2[data] -= 1

        new_stability = dataset1.stability + dataset2.stability
        return dataset1._create_new(intersected_data, new_stability)

    def group_by(self, key_func: Callable[[T], K], dataset: Dataset[T]) -> Dataset[Tuple[K, List[T]]]:
        """Group dataset by key function (stability doubles)

        Args:
            key_func: Function to extract grouping key from each element
            dataset: Input dataset

        Returns:
            Dataset of (key, group) pairs with doubled stability

        """
        # TODO: Implement group_by transformation
        groups = defaultdict(list)
        for data in dataset._get_data():
            groups[key_func(data)].append(data)
        
        grouped_data = list(groups.items())

        new_stabilty = 2 * dataset.stability
        return dataset._create_new(grouped_data, new_stabilty)

    def partition(self,
                  keys: List[K],
                  classifier: Callable[[T], K],
                  dataset: Dataset[T],
                  computation: Callable[[K, Dataset[T]], Any],
                  epsilon: Epsilon) -> List[Tuple[K, Any]]:
        """Partition dataset and apply computation to each partition

        Args:
            keys: List of expected partition keys
            classifier: Function to classify elements into partitions
            dataset: Input dataset
            computation: Function to apply to each partition
            epsilon: Privacy budget to spend on this operation

        Returns:
            List of (key, result) pairs for each partition

        """
        # TODO: Implement partition operation (advanced)
        # This is complex - focus on basic transformations first

        self._consume_budget(epsilon)

        buckets = defaultdict(list)

        for data in dataset._get_data():
            k = classifier(data)
            if k in keys:
                buckets[k].append(data)

        results = []
        self._in_partition = True
        self._partition_epsilon = epsilon
        try:
            for k in keys:
                shard = dataset._create_new(buckets[k], dataset.stability)
                result = computation(k, shard)
                results.append((k, result))
        finally:
            self._in_partition = False
            self._partition_epsilon = 0.0

        return results

    # ============================================================================
    # Differentially Private Measurements (Budget-Consuming) - STUDENT TODO
    # ============================================================================

    def count(self, dataset: Dataset[T], epsilon: Epsilon) -> DPResult:
        """Differentially private count measurement

        Args:
            dataset: Dataset to count
            epsilon: Privacy parameter

        Returns:
            DPResult with noisy count and epsilon spent

        """
        # TODO: Implement DP count measurement
        sensitivity = 1.0

        true_count = len(dataset)

        self._consume_budget(epsilon)

        effective_sensitivity = dataset.stability * sensitivity

        noisy_count = self._add_laplace_noise(true_count, effective_sensitivity, epsilon)

        return DPResult(noisy_count, epsilon)

    def sum(self,
            dataset: Dataset[float],
            epsilon: Epsilon,
            lower_bound: float,
            upper_bound: float) -> DPResult:
        """Differentially private sum measurement with bounded contributions

        Args:
            dataset: Dataset of numeric values to sum
            epsilon: Privacy parameter
            lower_bound: Lower bound on individual contributions
            upper_bound: Upper bound on individual contributions

        Returns:
            DPResult with noisy sum and epsilon spent

        """
        # TODO: Implement DP sum measurement

        self._consume_budget(epsilon)

        clamped_data = []
        for data in dataset._get_data():
            clamped_data.append(max(lower_bound, min(upper_bound, data)))

        true_sum = sum(clamped_data)

        base_sensitivity = max(abs(lower_bound), abs(upper_bound))

        effective_sensitivity = dataset.stability * base_sensitivity        

        noisy_sum = self._add_laplace_noise(true_sum, effective_sensitivity, epsilon)

        return DPResult(noisy_sum, epsilon)

        


    # ============================================================================
    # Noise Generation (PROVIDED - DO NOT MODIFY)
    # ============================================================================

    def _laplace_noise(self, scale: float) -> float:
        """Generate noise from the Laplace distribution

        Args:
            scale: Scale parameter (must be positive)

        Returns:
            Random sample from Laplace distribution

        Raises:
            ValueError: If scale is not positive
        """
        if scale <= 0:
            raise ValueError(f"Scale must be positive, got {scale}")

        return np.random.laplace(loc=0, scale=scale)

    def _add_laplace_noise(self, value: float, sensitivity: float, epsilon: float) -> float:
        """Add calibrated Laplace noise to a value

        This method is provided for you. The noise scale is sensitivity/epsilon,
        which ensures ε-differential privacy.

        Args:
            value: The true value to add noise to
            sensitivity: The sensitivity of the query
            epsilon: Privacy parameter

        Returns:
            Value with added noise
        """
        noise = self._laplace_noise(sensitivity / epsilon)
        return value + noise

    # ============================================================================
    # Convenience Methods (STUDENT TODO)
    # ============================================================================

    def reset_budget(self, new_budget: float) -> None:
        """Reset the privacy budget to a new value

        Args:
            new_budget: New total privacy budget

        STUDENT TODO: Reset both total and used budget.
        Validate that new_budget > 0.
        """
        # TODO: Implement budget reset
        if new_budget <= 0:
            raise ValueError("New budget value must be greater than 0")
        self._total_budget = new_budget
        self._used_budget = 0

    def budget_status(self) -> Dict[str, float]:
        """Get current budget status

        Returns:
            Dictionary with budget information
        """
        # TODO: Implement budget status reporting
        remaining = self._total_budget - self._used_budget
        return {
            "total_budget": self._total_budget,
            "used_budget": self._used_budget,
            "remaining_budget": remaining,
            "usage_percentage": (self._used_budget / self._total_budget) * 100,

        }

    def __str__(self) -> str:
        """String representation of DSL state

        """
        # TODO: Implement string representation
        status = self.budget_status()
        return (
            f"DP_DSL(budget={status['used_budget']:.3f}/{status['total_budget']:.3f}, "
            f"used={status['usage_percentage']:.1f}%, "
            f"remaining={status['remaining_budget']:.3f})"
        )

    def __repr__(self) -> str:
        """Detailed representation of DSL state"""
        return self.__str__()


# ============================================================================
# Factory Functions
# ============================================================================

def create_dsl(budget: float) -> DP_DSL:
    """Create a new DP_DSL instance

    Args:
        budget: Total privacy budget

    Returns:
        New DP_DSL instance
    """
    return DP_DSL(budget)
