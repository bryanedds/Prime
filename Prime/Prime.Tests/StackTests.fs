// Prime - A PRIMitivEs code library.
// Copyright (C) Bryan Edds.

namespace Prime.Tests
open System
open System.Diagnostics
open FsCheck
open FsCheck.NUnit
open Prime
module StackTests =

    type StackAction<'v> =
        | Conj of 'v
        | ConjMany of 'v list
        | Unconj
        | ReplaceAt of int * 'v
        | RemoveAt of int
        | MapIncrementFn
        | FilterWithFn
        | ReplaceWithFn of 'v
        | BranchFrom of int // continue from an earlier version rather than the latest

    /// Apply an action to an FStack and to the list that models it, leaving both unchanged when the action doesn't
    /// apply to an empty stack.
    let applyAction (list : 'v list) (stack : 'v FStack) (incrf : 'v -> 'v) (pred : 'v -> bool) action =
        match action with
        | Conj v -> (list @ [v], FStack.conj v stack)
        | ConjMany vs -> (list @ vs, FStack.conjMany vs stack)
        | Unconj -> if List.isEmpty list then (list, stack) else (List.take (List.length list - 1) list, FStack.unconj stack)
        | ReplaceAt (index, v) ->
            if List.isEmpty list then (list, stack)
            else
                let index = abs index % List.length list
                (List.updateAt index v list, FStack.replaceAt index v stack)
        | RemoveAt index ->
            if List.isEmpty list then (list, stack)
            else
                let index = abs index % List.length list
                (List.removeAt index list, FStack.removeAt index stack)
        | MapIncrementFn -> (List.map incrf list, FStack.map incrf stack)
        | FilterWithFn -> (List.filter pred list, FStack.filter pred stack)
        | ReplaceWithFn v -> (List.map (fun item -> if pred item then v else item) list, FStack.replace pred v stack)
        | BranchFrom _ -> (list, stack) // handled by eqListsAfterSteps

    /// Check that an FStack holds the same items in the same order as the list that models it, through every means of
    /// reading it.
    let eqList (list : 'v list) (stack : 'v FStack) =
        let items = List.toArray list
        FStack.length stack = items.Length &&
        FStack.isEmpty stack = (items.Length = 0) &&
        FStack.notEmpty stack = (items.Length <> 0) &&
        Seq.forall (fun i -> Unchecked.equals stack[i] items[i] && FStack.tryIndex i stack = Some items[i]) (seq { 0 .. dec items.Length }) &&
        FStack.tryIndex items.Length stack = None &&
        FStack.tryIndex -1 stack = None &&
        List.ofSeq (FStack.toSeq stack) = list &&
        FStack.toList stack = list &&
        List.ofArray (FStack.toArray stack) = list &&
        FStack.fold (fun acc v -> v :: acc) [] stack = List.rev list &&
        FStack.tryHead stack = List.tryHead list &&
        stack.Equals (FStack.ofList list) &&
        stack.GetHashCode () = (FStack.ofList list).GetHashCode ()

    /// Keeps every FStack produced by applying the actions in turn, then checks that each still equals the list that
    /// models it, so that later actions are known not to have changed earlier stacks - particularly ones that share a
    /// tail with later stacks conjoined onto them in place.
    let eqListsAfterSteps (initialList : int list) (actions : StackAction<int> array) (lookBackwards : bool) =
        let incrf = (+) 1
        let pred i = i % 2 = 0
        let versions = ResizeArray [(initialList, FStack.ofList initialList)]
        let mutable current = 0
        for action in actions do
            match action with
            | BranchFrom index -> current <- abs index % versions.Count
            | _ ->
                let (list, stack) = versions[current]
                versions.Add (applyAction list stack incrf pred action)
                current <- dec versions.Count
        let success =
            if lookBackwards
            then Seq.forall (fun (list, stack) -> eqList list stack) versions
            else let (list, stack) = versions[current] in eqList list stack
        if not success then
            Trace.WriteLine "FAILURE:"
            Trace.WriteLine (sprintf "Actions: %A" actions)
            for (list, stack) in versions do
                Trace.WriteLine (sprintf "list: %A\nstack: %A" list (List.ofSeq stack))
        success

    let getActionGen pred =
        Gen.filter pred Arb.generate<StackAction<int>>
        |> Gen.arrayOf
        |> Arb.fromGen

    [<Property (QuietOnSuccess = true)>]
    let fstackEqList (initialList : int list) (actions : StackAction<int> array) =
        eqListsAfterSteps initialList actions false

    [<Property (QuietOnSuccess = true)>]
    let fstackEqListsLookingBackwards (initialList : int list) =
        let actionGen = getActionGen (fun _ -> true)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fstackEqListsLookingBackwardsConjBranch (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | ConjMany _ | Unconj | BranchFrom _ -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fstackEqListsLookingBackwardsReplaceRemove (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | ReplaceAt _ | RemoveAt _ | BranchFrom _ -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fstackEqListsLookingBackwardsMapFilterReplace (initialList : int list) =
        let actionGen = getActionGen (function MapIncrementFn | FilterWithFn | ReplaceWithFn _ | Conj _ -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    /// Generates stacks large enough to span several levels of the trie, by growing to a length then conjoining,
    /// replacing and unconjoining at arbitrary indices of it and of earlier versions.
    [<Property (QuietOnSuccess = true, MaxTest = 30)>]
    let fstackLargeEqList (length : uint16) (replacements : (uint16 * int) list) (branches : (uint16 * int) list) (unconjs : byte) =
        let length = int length % 40000
        let items = Array.init length id
        let mutable stack = FStack.empty
        let snapshots = ResizeArray ()
        for i in 0 .. dec length do
            stack <- FStack.conj i stack
            if i % 997 = 0 then snapshots.Add (inc i, stack)

        // conjoining onto earlier versions copies their tails rather than claiming slots that later versions use
        let branchesOk =
            branches |> List.forall (fun (index, item) ->
                if snapshots.Count = 0 then true
                else
                    let (count, snapshot) = snapshots[int index % snapshots.Count]
                    let branch = FStack.conj item snapshot
                    branch[count] = item &&
                    FStack.length branch = inc count &&
                    (count >= length || stack[count] = count))

        // replacing anywhere leaves the stack replaced from unchanged
        let mutable replaced = stack
        let replacementsOk =
            replacements |> List.forall (fun (index, item) ->
                if length = 0 then true
                else
                    let index = int index % length
                    let previous = items[index]
                    let replaced' = FStack.replaceAt index item replaced
                    items[index] <- item
                    let ok = replaced'[index] = item && replaced[index] = previous
                    replaced <- replaced'
                    ok)

        // unconjoining crosses leaf boundaries back down through the trie
        let unconjs = min (int unconjs * 157) length
        let mutable shrunk = replaced
        for _ in 1 .. unconjs do shrunk <- FStack.unconj shrunk

        branchesOk &&
        replacementsOk &&
        Seq.forall (fun i -> stack[i] = i) (seq { 0 .. dec length }) &&
        FStack.toArray replaced = items &&
        FStack.toArray shrunk = Array.sub items 0 (length - unconjs) &&
        Seq.forall (fun (count, snapshot) -> FStack.toArray snapshot = Array.init count id) snapshots

    [<Property (QuietOnSuccess = true)>]
    let fstackOfSeqToSeqRoundTrips (items : int list) =
        List.ofSeq (FStack.ofSeq items) = items &&
        List.ofSeq (FStack.ofList items) = items &&
        List.ofSeq (FStack.ofArray (List.toArray items)) = items

    [<Property (QuietOnSuccess = true)>]
    let fstackOfArrayDoesNotAliasItsArray (items : int array) =
        let stack = FStack.ofArray items
        let expected = Array.copy items
        for i in 0 .. dec items.Length do items[i] <- items[i] + 1
        FStack.toArray stack = expected

    [<Property (QuietOnSuccess = true)>]
    let fstackEqualsAgreesWithListEquality (items : int list) (items2 : int list) =
        let stack = FStack.ofList items
        let stack2 = List.fold (fun stack item -> FStack.conj item stack) FStack.empty items2
        let equal = stack.Equals stack2
        equal = (items = items2) &&
        (not equal || stack.GetHashCode () = stack2.GetHashCode ())

    [<Property (QuietOnSuccess = true)>]
    let fstackContainsAndFindAgreeWithList (items : int list) (item : int) =
        let stack = FStack.ofList items
        FStack.contains item stack = List.contains item items &&
        FStack.tryFind (fun i -> i > item) stack = List.tryFind (fun i -> i > item) items &&
        FStack.remove (fun i -> i = item) stack |> FStack.toList = List.filter (fun i -> i <> item) items

    [<Property (QuietOnSuccess = true)>]
    let fstackIterVisitsInOrder (items : int list) =
        let visited = ResizeArray ()
        FStack.iter visited.Add (FStack.ofList items)
        List.ofSeq visited = items

    [<Property (QuietOnSuccess = true)>]
    let fstackSingletonHoldsItsItem (item : int) =
        let stack = FStack.singleton item
        FStack.length stack = 1 &&
        FStack.head stack = item &&
        FStack.isEmpty (FStack.unconj stack) &&
        FStack.tryUnconj FStack.empty<int> = None