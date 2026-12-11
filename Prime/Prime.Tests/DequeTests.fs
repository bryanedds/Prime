// Prime - A PRIMitivEs code library.
// Copyright (C) Bryan Edds.

namespace Prime.Tests
open System
open System.Diagnostics
open FsCheck
open FsCheck.NUnit
open Prime
module DequeTests =

    type DequeAction<'v> =
        | Conj of 'v
        | Cons of 'v
        | Tail
        | Initial
        | Rev
        | MapIncrementFn
        | FilterWithFn
        | AppendSelf

    /// Apply an action to an FDeque and to the list that models it, leaving both unchanged when the action doesn't
    /// apply to an empty deque.
    let applyAction (list : 'v list) (deque : 'v FDeque) (incrf : 'v -> 'v) (pred : 'v -> bool) action =
        match action with
        | Conj v -> (list @ [v], FDeque.conj v deque)
        | Cons v -> (v :: list, FDeque.cons v deque)
        | Tail -> if List.isEmpty list then (list, deque) else (List.tail list, FDeque.tail deque)
        | Initial -> if List.isEmpty list then (list, deque) else (List.take (List.length list - 1) list, FDeque.initial deque)
        | Rev -> (List.rev list, FDeque.rev deque)
        | MapIncrementFn -> (List.map incrf list, FDeque.map incrf deque)
        | FilterWithFn -> (List.filter pred list, FDeque.filter pred deque)
        | AppendSelf -> (list @ list, FDeque.append deque deque)

    /// Check that an FDeque holds the same items in the same order as the list that models it, through every means of
    /// reading it.
    let eqList (list : 'v list) (deque : 'v FDeque) =
        FDeque.length deque = List.length list &&
        FDeque.isEmpty deque = List.isEmpty list &&
        List.ofSeq (FDeque.toSeq deque) = list &&
        List.ofArray (FDeque.toArray deque) = list &&
        FDeque.fold (fun acc v -> v :: acc) [] deque = List.rev list &&
        FDeque.foldBack (fun v acc -> v :: acc) deque [] = list &&
        FDeque.tryHead deque = List.tryHead list &&
        FDeque.tryLast deque = List.tryLast list &&
        (match FDeque.tryTail deque with
         | Some tail -> List.ofSeq tail = List.tail list
         | None -> List.isEmpty list) &&
        (match FDeque.tryInitial deque with
         | Some initial -> List.ofSeq initial = List.take (List.length list - 1) list
         | None -> List.isEmpty list) &&
        (match FDeque.tryUncons deque with
         | Some (head, tail) -> Some head = List.tryHead list && List.ofSeq tail = List.tail list
         | None -> List.isEmpty list) &&
        (match FDeque.tryUnconj deque with
         | Some (initial, last) -> Some last = List.tryLast list && List.ofSeq initial = List.take (List.length list - 1) list
         | None -> List.isEmpty list)

    /// Keeps every FDeque produced by applying the actions in turn, then checks that each still equals the list that
    /// models it, so that later actions are known not to have changed earlier deques.
    let eqListsAfterSteps (initialList : int list) (actions : DequeAction<int> array) (lookBackwards : bool) =
        let incrf = (+) 1
        let pred i = i % 2 = 0
        let (lists, deques) =
            Array.fold
                (fun (lists, deques) action ->
                    match (lists, deques) with
                    | (list :: _, deque :: _) ->
                        let (list', deque') = applyAction list deque incrf pred action
                        (list' :: lists, deque' :: deques)
                    | (_, _) -> failwithumf ())
                ([initialList], [FDeque.ofList initialList])
                actions
        let success =
            if lookBackwards
            then List.forall2 eqList lists deques
            else eqList (List.head lists) (List.head deques)
        if not success then
            Trace.WriteLine "FAILURE:"
            List.iteri2 (fun i list deque ->
                if i > 0 then Trace.WriteLine (sprintf "After action %A" actions[i - 1])
                Trace.WriteLine (sprintf "list: %A\ndeque: %A" list (List.ofSeq deque)))
                (List.rev lists)
                (List.rev deques)
        success

    let getActionGen pred =
        Gen.filter pred Arb.generate<DequeAction<int>>
        |> Gen.arrayOf
        |> Arb.fromGen

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqList (initialList : int list) (actions : DequeAction<int> array) =
        eqListsAfterSteps initialList actions false

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqListsLookingBackwards (initialList : int list) =
        let actionGen = getActionGen (fun _ -> true)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqListsLookingBackwardsBothEnds (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | Cons _ | Tail | Initial -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqListsLookingBackwardsRev (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | Cons _ | Tail | Initial | Rev -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqListsLookingBackwardsMapFilterAppend (initialList : int list) =
        let actionGen = getActionGen (function MapIncrementFn | FilterWithFn | AppendSelf | Conj _ | Cons _ -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fdequeOfSeqToSeqRoundTrips (items : int list) (items2 : int list) =
        List.ofSeq (FDeque.ofSeq items) = items &&
        List.ofSeq (FDeque.ofList items) = items &&
        List.ofSeq (FDeque.ofCatLists items items2) = items @ items2

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqualsAgreesWithListEquality (items : int list) (items2 : int list) (split : int) =

        // build the first deque from two lists split at an arbitrary point so that its front and back divide
        // differently from the second's
        let split = if List.isEmpty items then 0 else abs split % (List.length items + 1)
        let (front, back) = List.splitAt split items
        let deque = FDeque.ofCatLists front back
        let deque2 = FDeque.ofList items2
        let equal = deque.Equals deque2
        equal = (items = items2) &&
        (not equal || deque.GetHashCode () = deque2.GetHashCode ())

    [<Property (QuietOnSuccess = true)>]
    let fdequeEqualsAfterHashingAgreesWithListEquality (items : int list) (items2 : int list) =

        // hash both first so that equality may use their cached hashes
        let deque = FDeque.ofList items
        let deque2 = List.fold (fun deque item -> FDeque.conj item deque) FDeque.empty items2
        deque.GetHashCode () |> ignore<int>
        deque2.GetHashCode () |> ignore<int>
        deque.Equals deque2 = (items = items2)

    [<Property (QuietOnSuccess = true)>]
    let fdequeContainsAgreesWithList (items : int list) (item : int) =
        FDeque.contains item (FDeque.ofList items) = List.contains item items

    [<Property (QuietOnSuccess = true)>]
    let fdequeChooseAgreesWithList (items : int list) =
        let chooser i = if i % 3 = 0 then Some (i * 2) else None
        List.ofSeq (FDeque.choose chooser (FDeque.ofList items)) = List.choose chooser items

    [<Property (QuietOnSuccess = true)>]
    let fdequeSingletonHoldsItsItem (item : int) =
        let deque = FDeque.singleton item
        FDeque.length deque = 1 &&
        FDeque.head deque = item &&
        FDeque.last deque = item &&
        FDeque.isEmpty (FDeque.tail deque) &&
        FDeque.isEmpty (FDeque.initial deque)