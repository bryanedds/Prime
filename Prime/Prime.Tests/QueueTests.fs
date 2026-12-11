// Prime - A PRIMitivEs code library.
// Copyright (C) Bryan Edds.

namespace Prime.Tests
open System
open System.Diagnostics
open FsCheck
open FsCheck.NUnit
open Prime
module QueueTests =

    type QueueAction<'v> =
        | Conj of 'v
        | Tail
        | Rev
        | MapIncrementFn
        | FilterWithFn
        | AppendSelf

    /// Apply an action to an FQueue and to the list that models it, leaving both unchanged when the action doesn't
    /// apply to an empty queue.
    let applyAction (list : 'v list) (queue : 'v FQueue) (incrf : 'v -> 'v) (pred : 'v -> bool) action =
        match action with
        | Conj v -> (list @ [v], FQueue.conj v queue)
        | Tail -> if List.isEmpty list then (list, queue) else (List.tail list, FQueue.tail queue)
        | Rev -> (List.rev list, FQueue.rev queue)
        | MapIncrementFn -> (List.map incrf list, FQueue.map incrf queue)
        | FilterWithFn -> (List.filter pred list, FQueue.filter pred queue)
        | AppendSelf -> (list @ list, FQueue.append queue queue)

    /// Check that an FQueue holds the same items in the same order as the list that models it, through every means of
    /// reading it.
    let eqList (list : 'v list) (queue : 'v FQueue) =
        FQueue.length queue = List.length list &&
        FQueue.isEmpty queue = List.isEmpty list &&
        FQueue.notEmpty queue = not (List.isEmpty list) &&
        List.ofSeq (FQueue.toSeq queue) = list &&
        List.ofArray (FQueue.toArray queue) = list &&
        FQueue.fold (fun acc v -> v :: acc) [] queue = List.rev list &&
        FQueue.foldBack (fun v acc -> v :: acc) queue [] = list &&
        FQueue.tryHead queue = List.tryHead list &&
        (match FQueue.tryUncons queue with
         | Some (head, tail) -> Some head = List.tryHead list && List.ofSeq tail = List.tail list
         | None -> List.isEmpty list) &&
        (match FQueue.tryTail queue with
         | Some tail -> List.ofSeq tail = List.tail list
         | None -> List.isEmpty list)

    /// Keeps every FQueue produced by applying the actions in turn, then checks that each still equals the list that
    /// models it, so that later actions are known not to have changed earlier queues.
    let eqListsAfterSteps (initialList : int list) (actions : QueueAction<int> array) (lookBackwards : bool) =
        let incrf = (+) 1
        let pred i = i % 2 = 0
        let (lists, queues) =
            Array.fold
                (fun (lists, queues) action ->
                    match (lists, queues) with
                    | (list :: _, queue :: _) ->
                        let (list', queue') = applyAction list queue incrf pred action
                        (list' :: lists, queue' :: queues)
                    | (_, _) -> failwithumf ())
                ([initialList], [FQueue.ofList initialList])
                actions
        let success =
            if lookBackwards
            then List.forall2 eqList lists queues
            else eqList (List.head lists) (List.head queues)
        if not success then
            Trace.WriteLine "FAILURE:"
            List.iteri2 (fun i list queue ->
                if i > 0 then Trace.WriteLine (sprintf "After action %A" actions[i - 1])
                Trace.WriteLine (sprintf "list: %A\nqueue: %A" list (List.ofSeq queue)))
                (List.rev lists)
                (List.rev queues)
        success

    let getActionGen pred =
        Gen.filter pred Arb.generate<QueueAction<int>>
        |> Gen.arrayOf
        |> Arb.fromGen

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqList (initialList : int list) (actions : QueueAction<int> array) =
        eqListsAfterSteps initialList actions false

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqListsLookingBackwards (initialList : int list) =
        let actionGen = getActionGen (fun _ -> true)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqListsLookingBackwardsConjTail (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | Tail -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqListsLookingBackwardsConjRev (initialList : int list) =
        let actionGen = getActionGen (function Conj _ | Rev | Tail -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqListsLookingBackwardsMapFilterAppend (initialList : int list) =
        let actionGen = getActionGen (function MapIncrementFn | FilterWithFn | AppendSelf | Conj _ -> true | _ -> false)
        Prop.forAll actionGen (fun actions -> eqListsAfterSteps initialList actions true)

    [<Property (QuietOnSuccess = true)>]
    let fqueueOfSeqToSeqRoundTrips (items : int list) =
        List.ofSeq (FQueue.ofSeq items) = items &&
        List.ofSeq (FQueue.ofList items) = items

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqualsAgreesWithListEquality (items : int list) (items2 : int list) (split : int) =

        // build the first queue partly by conj and partly by ofList so that its front and back divide differently
        // from the second's
        let split = if List.isEmpty items then 0 else abs split % (List.length items + 1)
        let (front, back) = List.splitAt split items
        let queue = List.fold (fun queue item -> FQueue.conj item queue) (FQueue.ofList front) back
        let queue2 = FQueue.ofList items2
        let equal = queue.Equals queue2
        equal = (items = items2) &&
        (not equal || queue.GetHashCode () = queue2.GetHashCode ())

    [<Property (QuietOnSuccess = true)>]
    let fqueueEqualsAfterHashingAgreesWithListEquality (items : int list) (items2 : int list) =

        // hash both first so that equality may use their cached hashes
        let queue = FQueue.ofList items
        let queue2 = List.fold (fun queue item -> FQueue.conj item queue) FQueue.empty items2
        queue.GetHashCode () |> ignore<int>
        queue2.GetHashCode () |> ignore<int>
        queue.Equals queue2 = (items = items2)

    [<Property (QuietOnSuccess = true)>]
    let fqueueContainsAgreesWithList (items : int list) (item : int) =
        FQueue.contains item (FQueue.ofList items) = List.contains item items

    [<Property (QuietOnSuccess = true)>]
    let fqueueChooseAgreesWithList (items : int list) =
        let chooser i = if i % 3 = 0 then Some (i * 2) else None
        List.ofSeq (FQueue.choose chooser (FQueue.ofList items)) = List.choose chooser items

    [<Property (QuietOnSuccess = true)>]
    let fqueueConcatAgreesWithList (lists : int list list) =
        let queue = FQueue.ofList (List.map (fun list -> list :> int seq) lists)
        List.ofSeq (FQueue.concat queue) = List.concat lists

    [<Property (QuietOnSuccess = true)>]
    let fqueueSingletonHoldsItsItem (item : int) =
        let queue = FQueue.singleton item
        FQueue.length queue = 1 &&
        FQueue.head queue = item &&
        FQueue.isEmpty (FQueue.tail queue)