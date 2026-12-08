"""
Reconstruction attack implementation as described by Nissim and Dinur.
"""

from itertools import chain, combinations, product
from typing import List, Tuple

from db import *

# A candidate is a guess on the `hiv` conditions of all the patients.
Candidate = List[HIV]

# A candidate with (public) patient names attached.
CandidateWithNames = List[Tuple[Name, HIV]]

# The result of our queries as a `float`, since we are releasing sums of `hiv` conditions with noise.
ResultQuery = float

def comb(k: int, ns: List[int]) -> List[List[int]]:
  """Generates the combination of elements in `ns` by taking groups of size `k`."""
  return list(map(list, combinations(ns, k)))

def indexes(db_size: int) -> List[List[Index]]:
  """Generates all possible combinations of indexes for a database of given `db_size`."""
  result = []
  for size in range(1, db_size + 1):
    result.extend(comb(size, list(range(db_size))))
  return result

def all_sums(db: DB, noise: Noise) -> List[ResultQuery]:
  """Performs the noisy sums of all combinations of indexes for a given database `db`. It calls `add`."""
  sums = []
  for idx in indexes(db_size(db)):
    sums.append(add(db, noise, idx))
  return sums

def sum_indexes(candidate: Candidate, idx: List[Index]) -> ResultQuery:
  """Given a candidate and some indexes `idx`, it performs the sum of the conditions (without noise)."""
  sum = 0
  for index in idx:
    sum += candidate[index]
  return sum

def all_sums_no_noise(candidate: Candidate) -> List[ResultQuery]:
  """Given a candidate, it performs the sums (without noise) of all combinations of indexes."""
  sums = []
  for idx in indexes(len(candidate)):
    sums.append(sum_indexes(candidate, idx))
  return sums

def generate_candidates(db: DB) -> List[Candidate]:
  """Given a database `db`, it generates all the possible candidates."""
  candidates = []
  for candidate in product([0.0, 1.0], repeat=db_size(db)):
    candidates.append(list(candidate))
  return candidates
  
def fit(noise_mag: Noise, results: List[ResultQuery], candidate: Candidate) -> bool:
  """
  This function will determine if exists a non-noisy sum on the candidate and a
  corresponding noisy sum in `results` whose distance is greater than `noise_mag`.
  """
  sums = all_sums_no_noise(candidate)
  if len(sums) != len(results):
    return False
  for exact, noisy in zip(sums, results):
    if abs(exact - noisy) > noise_mag:
      return False
  return True

def find_candidates(db: DB, noise: Noise) -> List[Candidate]:
  """Finds candidates whose non-noisy sums "fit" the noisy ones."""
  resultlist = []
  sums = all_sums(db, noise)
  candidates = generate_candidates(db)
  for candidate in candidates:
    if fit(noise, sums, candidate):
      resultlist.append(candidate)
  return resultlist

def attack(db: DB, noise: Noise) -> List[CandidateWithNames]:
  """Guess the conditions of all patients in the dataset."""
  resultnames = []
  patient_names = names(db)
  for candidate in find_candidates(db, noise):
    resultnames.append(list(zip(patient_names, candidate)))
  return resultnames
