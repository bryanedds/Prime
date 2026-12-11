// Prime - A PRIMitivEs code library.
// Copyright reserved for FSharpx.

namespace Prime
open System
open System.Collections
open System.Collections.Generic

/// Operations on the pair of lists that FQueue and FDeque keep their items in - a front list in order, then a back
/// list in reverse order.
[<RequireQualifiedAccess>]
module internal ListPair =

    /// Hash the items in order, folding in the reversed back list from its far end so that it needn't be reversed.
    let hash (front : 'T list) (rBack : 'T list) =
        let mutable hash = 1
        for item in front do hash <- 31 * hash + Unchecked.hash item
        let mutable backHash = 0
        let mutable power = 1
        for item in rBack do
            backHash <- backHash + power * Unchecked.hash item
            power <- power * 31
        hash * power + backHash

    /// Copy the items into an array in order.
    let toArray length (front : 'T list) (rBack : 'T list) =
        let items = Array.zeroCreate length
        let mutable i = 0
        for item in front do
            items[i] <- item
            i <- inc i
        let mutable j = dec length
        for item in rBack do
            items[j] <- item
            j <- dec j
        items

    /// Check that two pairs of lists of the same length hold equal items in the same order, comparing their first and
    /// last items before anything else since collections derived from one another usually differ at an end.
    let equals length (front : 'T list) (rBack : 'T list) (front2 : 'T list) (rBack2 : 'T list) =
        if refEq front front2 && refEq rBack rBack2 then true
        else
            let firstsDiffer =
                match (front, front2) with
                | (item :: _, item2 :: _) -> not (Unchecked.equals item item2)
                | (_, _) -> false
            let lastsDiffer =
                match (rBack, rBack2) with
                | (item :: _, item2 :: _) -> not (Unchecked.equals item item2)
                | (_, _) -> false
            if firstsDiffer || lastsDiffer then false
            else Array.forall2 Unchecked.equals (toArray length front rBack) (toArray length front2 rBack2)

    /// Fold over the items in order, copying the back list into an array rather than reversing it.
    let fold (folder : 'State -> 'T -> 'State) (state : 'State) (front : 'T list) (rBack : 'T list) =
        let mutable state = List.fold folder state front
        if not rBack.IsEmpty then
            let back = Array.ofList rBack
            for i in dec back.Length .. -1 .. 0 do state <- folder state back[i]
        state

    /// Fold over the items in reverse order, which is the back list's own order.
    let foldBack (folder : 'T -> 'State -> 'State) (front : 'T list) (rBack : 'T list) (state : 'State) =
        let state = List.fold (fun state item -> folder item state) state rBack
        List.foldBack folder front state

/// An enumerator over the items in a pair of lists in order, enumerating the front list in place and copying the back
/// list into an array only once reaching it rather than reversing it.
type internal ListPairEnumerator<'T> (front : 'T list, rBack : 'T list) =

    let mutable remaining = front
    let mutable inFront = true
    let mutable back = Unchecked.defaultof<'T array>
    let mutable backIndex = 0
    let mutable current = Unchecked.defaultof<'T>

    member this.MoveNext () =
        if inFront then
            match remaining with
            | item :: rest ->
                current <- item
                remaining <- rest
                true
            | [] ->
                inFront <- false
                back <- Array.ofList rBack
                backIndex <- back.Length
                this.MoveNext ()
        else
            backIndex <- dec backIndex
            if backIndex >= 0 then
                current <- back[backIndex]
                true
            else false

    interface IEnumerator<'T> with
        member this.MoveNext () = this.MoveNext ()
        member this.Current = current
        member this.Current = current :> obj
        member this.Reset () =
            remaining <- front
            inFront <- true
            back <- Unchecked.defaultof<'T array>
            backIndex <- 0
        member this.Dispose () = ()

/// FQueue is an ordered linear data structure where elements are added at the end (right)
/// and inspected and removed at the beginning (left). Ordering is by insertion history.
/// The qualities of the Queue structure make elements first in, first out (fifo).
/// "head" inspects the first or left-most element in the structure, while "conj"
/// inserts an element at the end, or right of the structure.
/// Purely functional (immutable) Queue based on Okasaki's batched queue.
/// Its length is kept so that it's known in constant time, and its hash is cached once computed.
///
/// Source code taken from - https://github.com/fsprojects/FSharpx.Collections/blob/3f566db698c832ea34b8c1f715d6891b2591d9f9/src/FSharpx.Collections/Deque.fs
/// Licensed under Apache-2.0 by its original authors.
type [<DefaultValue "[]">] FQueue<'T> internal (front : 'T list, rBack : 'T list, length : int) =
    let mutable hashCode = 0
    let mutable hashCodeComputed = false

    /// O(n). Make a queue of the given front list and reversed back list.
    new (front : 'T list, rBack : 'T list) = FQueue<'T> (front, rBack, front.Length + rBack.Length)

    member internal this.front = front
    member internal this.rBack = rBack
    member internal this.HashCodeComputed = hashCodeComputed

    override this.GetHashCode() =
        if not hashCodeComputed then
            hashCode <- ListPair.hash front rBack
            hashCodeComputed <- true
        hashCode

    override this.Equals(other) =
        match other with
        | :? FQueue<'T> as y -> (this :> IEquatable<FQueue<'T>>).Equals y
        | _ -> false

    /// O(1). Returns a new queue with the element added to the end. (Enqueue)
    member this.Conj x =
        match front with
        | [] -> FQueue(List.rev (x :: rBack), [], inc length)
        | _ -> FQueue(front, x :: rBack, inc length)

    /// O(1). Returns the first element. (Peek)
    member this.Head =
        match front with
        | hd :: _ -> hd
        | _ -> raise(new System.Exception("Queue is empty"))

    /// O(1). Returns option first element
    member this.TryHead =
        match front with
        | hd :: _ -> Some(hd)
        | _ -> None

    /// O(1). Returns true if the queue has no elements.
    member this.IsEmpty = front.IsEmpty

    /// O(1). Returns true if the queue has elements.
    member this.NotEmpty = not front.IsEmpty

    /// O(1). Returns the count of elememts.
    member this.Length = length

    /// O(n). Returns queue reversed.
    member this.Rev() =
        match rBack, front with
        | [], r -> FQueue((List.rev r), [], length)
        | f, r -> FQueue(f, r, length)

    /// O(1) amortized, O(n) worst-case. Returns a new queue of the elements trailing the first element. (Dequeue)
    member this.Tail =
        match front with
        | _ :: tl ->
            match tl, rBack with
            | [], r -> FQueue((List.rev r), [], dec length)
            | f, r -> FQueue(f, r, dec length)
        | _ -> raise(new System.Exception("Queue is empty"))

    /// O(1) amortized, O(n) worst-case. Returns option queue of the elements trailing the first element.
    member this.TryTail =
        match front with
        | _ :: tl ->
            match tl, rBack with
            | [], r -> Some(FQueue((List.rev r), [], dec length))
            | f, r -> Some(FQueue(f, r, dec length))
        | _ -> None

    /// O(1) amortized, O(n) worst-case. Returns the first element and tail.
    member this.Uncons =
        match front with
        | hd :: tl ->
            hd,
            (match tl, rBack with
             | [], r -> FQueue((List.rev r), [], dec length)
             | f, r -> FQueue(f, r, dec length))
        | _ -> raise(new System.Exception("Queue is empty"))

    /// O(1) amortized, O(n) worst-case. Returns option first element and tail.
    member this.TryUncons =
        match front with
        | hd :: tl ->
            match tl, rBack with
            | [], r -> Some(hd, FQueue((List.rev r), [], dec length))
            | f, r -> Some(hd, FQueue(f, r, dec length))
        | _ -> None

    /// O(n). Returns a queue of the list
    static member OfList (xs : 'T list) =
        FQueue<'T>(xs, [], xs.Length)

    /// O(n). Returns a queue of the seq.
    static member OfSeq xs =
        FQueue<'T>.OfList (List.ofSeq xs)

    interface IEquatable<FQueue<'T>> with
        member this.Equals(y: FQueue<'T>) =
            if refEq this y then true
            elif length <> y.Length then false
            elif hashCodeComputed && y.HashCodeComputed && hashCode <> y.GetHashCode () then false
            else ListPair.equals length front rBack y.front y.rBack

    interface IEnumerable<'T> with
        member this.GetEnumerator() =
            new ListPairEnumerator<'T> (front, rBack) :> IEnumerator<'T>

    interface IEnumerable with
        member this.GetEnumerator() =
            new ListPairEnumerator<'T> (front, rBack) :> IEnumerator

    interface IReadOnlyCollection<'T> with
        member this.Count = length

[<RequireQualifiedAccess>]
module FQueue =

    /// O(1) amortized, O(n), worst case. Returns the first element and tail.
    let (|Cons|Nil|)(q: FQueue<'T>) =
        match q.TryUncons with
        | Some(a, b) -> Cons(a, b)
        | None -> Nil

    /// O(1). Returns a new queue with the element added to the end. (enqueue)
    let inline conj (x: 'T) (q: FQueue<'T>) = q.Conj x

    /// O(1). Returns queue of no elements.
    let empty<'T> : FQueue<'T> = FQueue<_>([], [], 0)

    /// O(n). Applies a function to each element of the queue, threading an accumulator argument through the computation, left to right.
    let fold (f: ('State -> 'T -> 'State)) (state: 'State) (q: FQueue<'T>) =
        ListPair.fold f state q.front q.rBack

    /// O(n). Applies a function to each element of the queue, threading an accumulator argument through the computation, right to left.
    let foldBack (f: ('T -> 'State -> 'State)) (q: FQueue<'T>) (state: 'State) =
        ListPair.foldBack f q.front q.rBack state

    /// O(1). Returns the first element. (peek)
    let inline head(q: FQueue<'T>) = q.Head

    /// O(1). Returns option first element.
    let inline tryHead(q: FQueue<'T>) = q.TryHead

    /// O(1). Returns true if the queue has no elements.
    let inline isEmpty(q: FQueue<'T>) = q.IsEmpty

    /// O(1). Returns true if the queue has elements.
    let inline notEmpty(q: FQueue<'T>) = q.NotEmpty

    /// O(1). Returns the count of elememts.
    let inline length(q: FQueue<'T>) = q.Length

    /// Check that an FQueue contains the given item.
    let contains item (q: FQueue<'T>) = List.contains item q.front || List.contains item q.rBack

    /// O(n). Returns a queue of the list
    let ofList xs = FQueue.OfList xs

    /// O(n). Returns a queue of the seq.
    let ofSeq xs = FQueue.OfSeq xs

    /// O(n). Returns queue reversed.
    let inline rev(q: FQueue<'T>) = q.Rev()

    /// O(1). The singleton queue.
    let inline singleton x = conj x empty

    /// O(1) amortized, O(n) worst-case. Returns a new queue of the elements trailing the first element. (dequeue)
    let inline tail(q: FQueue<'T>) = q.Tail

    /// O(1) amortized, O(n) worst-case. Returns option queue of the elements trailing the first element
    let inline tryTail(q: FQueue<'T>) = q.TryTail

    /// O(n). Views the given queue as a sequence.
    let inline toSeq(q: FQueue<'T>) = q :> seq<'T>

    /// O(n). Copies the given queue into an array.
    let toArray(q: FQueue<'T>) = ListPair.toArray q.Length q.front q.rBack

    /// O(1) amortized, O(n) worst-case. Returns the first element and tail.
    let inline uncons(q: FQueue<'T>) = q.Uncons

    /// O(1) amortized, O(n) worst-case. Returns option first element and tail.
    let inline tryUncons(q: FQueue<'T>) = q.TryUncons

    /// O(n). Map over the elements of a queue.
    let map mapper (q: FQueue<'T>) : FQueue<'T2> =
        ofList (foldBack (fun item items -> mapper item :: items) q [])

    /// O(n). Filter the elements of a queue.
    let filter pred (q: FQueue<'T>) =
        ofList (foldBack (fun item items -> if pred item then item :: items else items) q [])

    /// O(n). Iterate over the elements of a queue.
    let iter action (q: FQueue<'T>) =
        fold (fun () item -> action item) () q

    /// O(n). Choose over the elements of a queue.
    let choose chooser (q: FQueue<'T>) : FQueue<'T2> =
        ofList (foldBack (fun item items -> match chooser item with Some item' -> item' :: items | None -> items) q [])

    /// O(n). Append one queue to another.
    let append (q: FQueue<'T>) (q2: FQueue<'T>) =
        ofList (foldBack (fun item items -> item :: items) q (foldBack (fun item items -> item :: items) q2 []))

    /// O(n). Concat implemented in terms of seq (to save some development time).
    let concat (q: FQueue<'T seq>) = Seq.concat q |> ofSeq

[<AutoOpen>]
module FQueueOperators =

    /// FQueue pattern matching.
    let (|EmptyFQueue|NonEmptyFQueue|) (q : 'a FQueue) =
        if q.IsEmpty
        then EmptyFQueue
        else NonEmptyFQueue q