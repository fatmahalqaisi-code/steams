import Std

namespace CollectionCache

/-
<?why>to keep memory usage bounded while browsing smoothly
<?what>limit cached collections and items prefetch nearby data and reset during inactivity
<?how>prune with a buffer preserve visible items and reset safely once per inactivity period
-/

abbrev Timestamp := Nat

abbrev Msec := Nat

abbrev Length := Nat

abbrev Percent := Nat

abbrev Collection (Item : Type u) := List Item

structure CacheConfig where
  maxItemsPerCollection : {value : Length // value > 0}
  targetItemsAfterInsertion : {value : Length // 0 < value ∧ value < maxItemsPerCollection.val}
  maxCachedCollections : {value : Length // value > 0}
  prefetchRemainingPercent : {value : Percent // value ≤ 100}
  userIdleMs : {value : Msec // value > 0}

inductive ScrollDirection where
  | towardEarlier
  | towardLater

inductive ResetState where
  | Running
  | ResetRequested
  | ReadyToReset

structure ResetTiming where
  lastUserInputAtMs : Timestamp
  resetState : ResetState
  resetUsedForIdlePeriod : Bool := false

structure ResetReadiness where
  userInteractionActive : Bool
  currentStateSaved : Bool
  pendingWorkRecoverable : Bool

/-<proposition>pruning is needed when incoming items would exceed the item limit-/
def PruningNeeded (config : CacheConfig) (cachedItemCount incomingItemCount : Length) : Prop :=
  let itemCountAfterInsertion : Length := cachedItemCount + incomingItemCount
  itemCountAfterInsertion > config.maxItemsPerCollection.val

/-<proposition>keep the collection unchanged when incoming items fit-/
def UnchangedWhenItemsFit {Item : Type u} (config : CacheConfig)
    (collectionBeforePruning collectionAfterPruning : Collection Item)
    (incomingItemCount : Length) : Prop :=
  let itemCountAfterInsertion : Length := collectionBeforePruning.length + incomingItemCount
  let itemsFit : Prop := itemCountAfterInsertion ≤ config.maxItemsPerCollection.val
  let collectionUnchanged : Prop := collectionAfterPruning = collectionBeforePruning
  itemsFit → collectionUnchanged

/-<proposition>when pruning is needed and insertion fits keep enough visible items while targeting the total after insertion-/
def ItemCountAfterPruning (config : CacheConfig)
    (cachedItemCount visibleItemCount incomingItemCount itemCountAfterPruning : Length) : Prop :=
  let retentionRoom : Length := config.targetItemsAfterInsertion.val - incomingItemCount
  let itemsToKeep : Length := max visibleItemCount retentionRoom
  let visibleAndIncomingFit : Prop := visibleItemCount + incomingItemCount ≤ config.maxItemsPerCollection.val
  let pruningApplicable : Prop :=
    PruningNeeded config cachedItemCount incomingItemCount ∧ visibleAndIncomingFit
  let retainedCountMatches : Prop := itemCountAfterPruning = itemsToKeep
  pruningApplicable → retainedCountMatches

/-<proposition>insert nothing when visible and incoming items together exceed the limit-/
def DeferWhenVisibleItemsBlock (config : CacheConfig)
    (visibleItemCount incomingItemCount insertedItemCount : Length) : Prop :=
  let visibleAndIncomingItemCount : Length := visibleItemCount + incomingItemCount
  let visibleItemsBlockInsertion : Prop := visibleAndIncomingItemCount > config.maxItemsPerCollection.val
  let insertionDeferred : Prop := insertedItemCount = 0
  visibleItemsBlockInsertion → insertionDeferred

/-<proposition>retained and incoming items together must fit within the item limit-/
def ItemInsertionAllowed (config : CacheConfig) (itemCountAfterPruning incomingItemCount : Length) : Prop :=
  let itemCountAfterInsertion : Length := itemCountAfterPruning + incomingItemCount
  itemCountAfterInsertion ≤ config.maxItemsPerCollection.val

/-<proposition>eviction is needed before adding a collection when the cache is full-/
def CollectionEvictionNeeded (config : CacheConfig)
    (cachedCollectionCount : {value : Length // value ≤ config.maxCachedCollections.val}) : Prop :=
  cachedCollectionCount.val = config.maxCachedCollections.val

/-<proposition>adding one collection requires room within the cached collection limit-/
def CollectionInsertionAllowed (config : CacheConfig)
    (cachedCollectionCount : {value : Length // value ≤ config.maxCachedCollections.val}) : Prop :=
  let collectionCountAfterInsertion : Length := cachedCollectionCount.val + 1
  collectionCountAfterInsertion ≤ config.maxCachedCollections.val

/-<proposition>the evicted collection was accessed no more recently than any retained collection-/
def EvictLeastRecent (evictedAccessTime : Timestamp) (retainedAccessTimes : List Timestamp) : Prop :=
  ∀ accessTime ∈ retainedAccessTimes,
    evictedAccessTime ≤ accessTime

/-<proposition>before inserting one collection evict a least recently accessed collection only when the cache is full-/
def CollectionsAfterPruning {CachedCollection : Type u} (config : CacheConfig)
    (collectionsBeforePruning collectionsAfterPruning : List CachedCollection)
    (lastAccessTime : CachedCollection → Timestamp) : Prop :=
  let cacheWithinLimit : Prop := collectionsBeforePruning.length ≤ config.maxCachedCollections.val
  let cacheFull : Prop := collectionsBeforePruning.length = config.maxCachedCollections.val
  let roomForInsertion : Prop := collectionsAfterPruning.length + 1 ≤ config.maxCachedCollections.val
  let retainedAccessTimes : List Timestamp := collectionsAfterPruning.map lastAccessTime
  let leastRecentCollectionEvicted : Prop :=
    ∃ evictedCollection,
      collectionsBeforePruning.Perm (evictedCollection :: collectionsAfterPruning) ∧
      EvictLeastRecent (lastAccessTime evictedCollection) retainedAccessTimes
  let cacheUnchanged : Prop := collectionsAfterPruning = collectionsBeforePruning
  let evictionWhenFull : Prop := cacheFull → leastRecentCollectionEvicted
  let unchangedWhenSpaceAvailable : Prop := ¬ cacheFull → cacheUnchanged
  cacheWithinLimit ∧ roomForInsertion ∧ evictionWhenFull ∧ unchangedWhenSpaceAvailable

/-<proposition>evict items from the direction opposite to scrolling-/
def EvictionOpposesScroll (scrollDirection evictionDirection : ScrollDirection) : Prop :=
  scrollDirection ≠ evictionDirection

/-<proposition>cached collections and their item counts must stay within their limits-/
def CacheWithinLimits {Item : Type u} (config : CacheConfig)
    (cachedCollections : List (Collection Item)) : Prop :=
  let collectionCountWithinLimit : Prop := cachedCollections.length ≤ config.maxCachedCollections.val
  let itemCountsWithinLimit : Prop :=
    ∀ collection ∈ cachedCollections, collection.length ≤ config.maxItemsPerCollection.val
  collectionCountWithinLimit ∧ itemCountsWithinLimit

/-<proposition>all visible items must survive pruning in their original order-/
def VisibleItemsPreserved {Item : Type u}
    (visibleItems collectionAfterPruning : Collection Item) : Prop :=
  visibleItems.Sublist collectionAfterPruning

/-<proposition>user state must remain unchanged-/
def UserStatePreserved {UserState : Sort u} (stateBefore stateAfter : UserState) : Prop :=
  stateAfter = stateBefore

/-<proposition>fetch near the loaded edge when more items exist and no fetch is in progress-/
def PrefetchNeeded (config : CacheConfig)
    (remainingItemCountInScrollDirection cachedItemCount : Length) (moreItemsAvailable fetchInProgress : Bool) : Prop :=
  let prefetchThreshold : Length := cachedItemCount * config.prefetchRemainingPercent.val / 100
  let nearLoadedEdge : Prop := remainingItemCountInScrollDirection ≤ prefetchThreshold
  let fetchCanStart : Prop := moreItemsAvailable = true ∧ fetchInProgress = false
  fetchCanStart ∧ nearLoadedEdge

/-<proposition>reset requires sufficient inactivity no interaction saved state recoverable work and no previous reset in this idle period-/
def ResetReady (config : CacheConfig) (nowMs : Timestamp)
    (timing : ResetTiming) (readiness : ResetReadiness) : Prop :=
  let idleDeadlineMs : Timestamp := timing.lastUserInputAtMs + config.userIdleMs.val
  let idleLongEnough : Prop := idleDeadlineMs ≤ nowMs
  let resetUnused : Prop := timing.resetUsedForIdlePeriod = false
  let safeToReset : Prop :=
    readiness.userInteractionActive = false ∧
    readiness.currentStateSaved = true ∧
    readiness.pendingWorkRecoverable = true
  idleLongEnough ∧ resetUnused ∧ safeToReset

/-<proposition>reset must be performed when all readiness conditions hold-/
def ResetRequired (config : CacheConfig) (nowMs : Timestamp)
    (timing : ResetTiming) (readiness : ResetReadiness) (resetPerformed : Bool) : Prop :=
  let readyToReset : Prop := ResetReady config nowMs timing readiness
  let resetCompleted : Prop := resetPerformed = true
  readyToReset → resetCompleted

/-<proposition>restore the saved reset timing with the reset recorded and the running state-/
def ResetPersistedAcrossReload (persistedTiming restoredTiming : ResetTiming) : Prop :=
  let resetRecorded : Prop := persistedTiming.resetUsedForIdlePeriod = true
  let timingRestored : Prop := restoredTiming = { persistedTiming with resetState := .Running }
  resetRecorded ∧ timingRestored

/-<proposition>only user input starts a new idle period and clears the recorded reset-/
def IdlePeriodTracksUserInput (nowMs : Timestamp) (userInputOccurred : Bool)
    (timingBefore timingAfter : ResetTiming) : Prop :=
  let newIdlePeriod : Prop :=
    timingAfter.lastUserInputAtMs = nowMs ∧
    timingAfter.resetUsedForIdlePeriod = false ∧
    timingAfter.resetState = .Running
  let inputTimeUnchanged : Prop := timingAfter.lastUserInputAtMs = timingBefore.lastUserInputAtMs
  let recordedResetPreserved : Prop :=
    timingBefore.resetUsedForIdlePeriod = true → timingAfter.resetUsedForIdlePeriod = true
  let sameIdlePeriod : Prop := inputTimeUnchanged ∧ recordedResetPreserved
  let inputStartsNewPeriod : Prop := userInputOccurred = true → newIdlePeriod
  let noInputPreservesPeriod : Prop := userInputOccurred = false → sameIdlePeriod
  inputStartsNewPeriod ∧ noInputPreservesPeriod

/-<proposition>start running with the current interaction timestamp and no recorded reset-/
def FreshStart (nowMs : Timestamp) (timing : ResetTiming) : Prop :=
  let inputTimeInitialized : Prop := timing.lastUserInputAtMs = nowMs
  let resetUnused : Prop := timing.resetUsedForIdlePeriod = false
  let running : Prop := timing.resetState = .Running
  inputTimeInitialized ∧ resetUnused ∧ running

end CollectionCache
