// Prime - A PRIMitivEs code library.
// Copyright reserved for FSharpx.

namespace Prime
open System
open System.Collections
open System.Collections.Generic

/// Double-ended queue is an ordered linear structure implementing the signature of List
/// (head, tail, cons) as well as the mirror-image Vector signature (last, initial, conj). "head" inspects
/// the first or left-most element in the structure, while "last" inspects the last or
/// right-most element. "rev" (reverse) has time complexity O(1). Ordering is by insertion history.
///
/// Source code taken from - https://github.com/fsprojects/FSharpx.Collections/blob/3f566db698c832ea34b8c1f715d6891b2591d9f9/src/FSharpx.Collections/Queue.fs
/// Licensed under Apache-2.0 by its original authors.
type [<DefaultValue "[]">] FDeque<'T> internal (front : 'T list, rBack : 'T list, length : int) =
    let mutable hashCode = 0
    let mutable hashCodeComputed = false

    /// O(n). Make a deque of the given front list and reversed back list.
    new (front : 'T list, rBack : 'T list) = FDeque<'T> (front, rBack, front.Length + rBack.Length)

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
        | :? FDeque<'T> as y -> (this :> IEquatable<FDeque<'T>>).Equals y
        | _ -> false

    /// O(1). Returns a new deque with the element added to the end.
    member this.Conj x =
        FDeque(front, x :: rBack, inc length)

    /// O(1). Returns a new deque with the element added to the beginning.
    member this.Cons x =
        FDeque(x :: front, rBack, inc length)

    /// O(1) amortized, O(n), worst case. Returns first element.
    member this.Head =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | hd :: _, _ -> hd
        | [], xs -> List.last xs

    /// O(1) amortized, O(n), worst case. Returns option first element.
    member this.TryHead: 'T option =
        match front, rBack with
        | [], [] -> None
        | hd :: _, _ -> Some(hd)
        | [], xs -> Some(List.last xs)

    /// O(1) amortized, O(n), worst case. Returns the first element.
    member this.Initial =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | _, _ :: xs -> FDeque(front, xs, dec length)
        | _, [] -> //splits front in two, favoring frontbot for odd length
            let half = front.Length / 2
            let a = Array.ofList front
            let frontA = Array.create half front.Head
            let rBackA = Array.create ((front.Length - half) - 1) front.Head
            Array.blit a 0 frontA 0 frontA.Length
            Array.blit a frontA.Length rBackA 0 rBackA.Length
            let rBackA' = Array.rev rBackA
            FDeque(List.ofArray frontA, List.ofArray rBackA', dec length)

    /// O(1) amortized, O(n), worst case. Returns option first element.
    member this.TryInitial =
        match front, rBack with
        | [], [] -> None
        | _, _ :: xs -> Some(FDeque(front, xs, dec length))
        | _, [] -> //splits front in two, favoring frontbot for odd length
            let half = front.Length / 2
            let a = Array.ofList front
            let frontA = Array.create half front.Head
            let rBackA = Array.create ((front.Length - half) - 1) front.Head
            Array.blit a 0 frontA 0 frontA.Length
            Array.blit a frontA.Length rBackA 0 rBackA.Length
            let rBackA' = Array.rev rBackA
            Some(FDeque(List.ofArray frontA, List.ofArray rBackA', dec length))

    /// O(1). Returns true if the deque has no elements.
    member this.IsEmpty =
        match front, rBack with
        | [], [] -> true
        | _ -> false

    /// O(1) amortized, O(n), worst case. Returns the last element.
    member this.Last =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | xs, [] -> List.last xs
        | _, hd :: _ -> hd

    /// O(1) amortized, O(n), worst case. Returns option last element.
    member this.TryLast =
        match front, rBack with
        | [], [] -> None
        | xs, [] -> Some(List.last xs)
        | _, hd :: _ -> Some(hd)

    /// O(1). Returns the count of elememts.
    member this.Length = length

    /// O(1). Returns deque reversed.
    member this.Rev = (new FDeque<'T>(rBack, front, length))

    /// O(1) amortized, O(n), worst case. Returns a new deque of the elements trailing the first element.
    member this.Tail =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | _ :: xs, _ -> FDeque(xs, rBack, dec length)
        | [], [ _ ] -> FDeque([], [], 0)
        | _, _ -> //splits rear in two, favoring rearbot for odd length
            let a = Array.ofList rBack
            let half = a.Length / 2
            let frontA = Array.create half Unchecked.defaultof<_>
            let rBackA = Array.create ((a.Length - half) - 1) Unchecked.defaultof<_>
            Array.blit a 0 rBackA 0 rBackA.Length
            Array.blit a rBackA.Length frontA 0 frontA.Length
            let frontA' = Array.rev frontA
            FDeque(List.ofArray frontA', List.ofArray rBackA, dec length)

    /// O(1) amortized, O(n), worst case. Returns option deque of the elements trailing the first element.
    member this.TryTail =
        match front, rBack with
        | [], [] -> None
        | _ :: xs, _ -> Some(FDeque(xs, rBack, dec length))
        | _, _ -> //splits rear in two, favoring rearbot for odd length
            let half = rBack.Length / 2
            let a = Array.ofList rBack
            let frontA = Array.create half rBack.Head
            let rBackA = Array.create ((rBack.Length - half) - 1) rBack.Head
            Array.blit a 0 rBackA 0 rBackA.Length
            Array.blit a rBackA.Length frontA 0 frontA.Length
            let frontA' = Array.rev frontA
            Some(FDeque(List.ofArray frontA', List.ofArray rBackA, dec length))

    /// O(1) amortized, O(n), worst case. Returns the first element and tail.
    member this.Uncons =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | _, _ -> this.Head, this.Tail

    /// O(1) amortized, O(n), worst case. Returns option first element and tail.
    member this.TryUncons =
        match front, rBack with
        | [], [] -> None
        | _, _ -> Some(this.Head, this.Tail)

    /// O(1) amortized, O(n), worst case. Returns init and the last element.
    member this.Unconj =
        match front, rBack with
        | [], [] -> raise(new System.Exception("Deque is empty"))
        | _, _ -> this.Initial, this.Last

    /// O(1) amortized, O(n), worst case. Returns option init and the last element.
    member this.TryUnconj =
        match front, rBack with
        | [], [] -> None
        | _, _ -> Some(this.Initial, this.Last)

    /// O(n). Returns a deque of the list
    static member OfList (xs : 'T list) =
        FDeque<'T>(xs, [], xs.Length)

    /// O(n). Returns a deque of the seq.
    static member OfSeq xs =
        FDeque<'T>.OfList (List.ofSeq xs)

    interface IEquatable<FDeque<'T>> with
        member this.Equals(y) =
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
module FDeque =

    /// O(1) amortized, O(n), worst case. Returns the first element and tail.
    let (|Cons|Nil|)(q: FDeque<'T>) =
        match q.TryUncons with
        | Some(a, b) -> Cons(a, b)
        | None -> Nil

    /// O(1) amortized, O(n), worst case. Returns initial and last.
    let (|Conj|Nil|)(q: FDeque<'T>) =
        match q.TryUnconj with
        | Some(a, b) -> Conj(a, b)
        | None -> Nil

    /// O(1). Returns a new deque with the element added to the end.
    let inline conj (x: 'T) (q: FDeque<'T>) = q.Conj x

    /// O(1). Returns a new deque with the element added to the beginning.
    let inline cons (x: 'T) (q: FDeque<'T>) = q.Cons x

    /// O(1). Returns deque of no elements.
    let empty<'T> = FDeque<'T>(List.Empty, List.Empty, 0)

    /// O(n). Applies a function to each element of the deque, threading an accumulator argument through the computation, left to right
    let fold (f: ('State -> 'T -> 'State)) (state: 'State) (q: FDeque<'T>) =
        ListPair.fold f state q.front q.rBack

    /// O(n). Applies a function to each element of the deque, threading an accumulator argument through the computation, right to left
    let foldBack (f: ('T -> 'State -> 'State)) (q: FDeque<'T>) (state: 'State) =
        ListPair.foldBack f q.front q.rBack state

    /// O(1) amortized, O(n), worst case. Returns the first element.
    let inline head(q: FDeque<'T>) = q.Head

    /// O(1) amortized, O(n), worst case. Returns option first element.
    let inline tryHead(q: FDeque<'T>) = q.TryHead

    /// O(1) amortized, O(n), worst case. Returns a new deque of the elements before the last element.
    let inline initial(q: FDeque<'T>) = q.Initial

    /// O(1) amortized, O(n), worst case. Returns option deque of the elements before the last element.
    let inline tryInitial(q: FDeque<'T>) = q.TryInitial

    /// O(1). Returns true if the deque has no elements.
    let inline isEmpty(q: FDeque<'T>) = q.IsEmpty

    /// O(1) amortized, O(n), worst case. Returns the last element.
    let inline last(q: FDeque<'T>) = q.Last

    /// O(1) amortized, O(n), worst case. Returns option last element.
    let inline tryLast(q: FDeque<'T>) = q.TryLast

    /// O(1). Returns the count of elememts.
    let inline length(q: FDeque<'T>) = q.Length

    /// Check that an FDeque contains the given item.
    let contains item (q: FDeque<'T>) = List.contains item q.front || List.contains item q.rBack

    /// O(n), worst case. Returns a deque of the two lists concatenated.
    let ofCatLists (xs: 'T list) (ys: 'T list) = FDeque<'T>(xs, (List.rev ys), xs.Length + ys.Length)

    /// O(n). Returns a deque of the list
    let ofList xs = FDeque.OfList xs

    /// O(n). Returns a deque of the seq.
    let ofSeq xs = FDeque.OfSeq xs

    /// O(1). Returns deque reversed.
    let inline rev(q: FDeque<'T>) = q.Rev

    /// O(1). Returns a deque of one element.
    let singleton(x: 'T) = FDeque<'T>([ x ], List.Empty, 1)

    /// O(1) amortized, O(n), worst case. Returns a new deque of the elements trailing the first element.
    let inline tail(q: FDeque<'T>) = q.Tail

    /// O(1) amortized, O(n), worst case. Returns option deque of the elements trailing the first element.
    let inline tryTail(q: FDeque<'T>) = q.TryTail

    /// O(1) amortized, O(n), worst case. Returns init and the last element.
    let inline uncons(q: FDeque<'T>) = q.Uncons

    /// O(1) amortized, O(n), worst case. Returns option init and the last element.
    let inline tryUncons(q: FDeque<'T>) = q.TryUncons

    /// O(1) amortized, O(n), worst case. Returns the first element and tail.
    let inline unconj(q: FDeque<'T>) = q.Unconj

    /// O(n). Views the given deque as a sequence.
    let inline toSeq(q: FDeque<'T>) = q :> seq<'T>

    /// O(1) amortized, O(n), worst case. Returns option first element and tail.
    let inline tryUnconj(q: FDeque<'T>) = q.TryUnconj

    /// O(n). Copies the given deque into an array.
    let toArray(q: FDeque<'T>) = ListPair.toArray q.Length q.front q.rBack

    /// O(n). Map over the elements of a deque.
    let map mapper (q: FDeque<'T>) : FDeque<'T2> =
        ofList (foldBack (fun item items -> mapper item :: items) q [])

    /// O(n). Filter the elements of a deque.
    let filter pred (q: FDeque<'T>) =
        ofList (foldBack (fun item items -> if pred item then item :: items else items) q [])

    /// O(n). Iterate over the elements of a deque.
    let iter action (q: FDeque<'T>) =
        fold (fun () item -> action item) () q

    /// O(n). Choose over the elements of a deque.
    let choose chooser (q: FDeque<'T>) : FDeque<'T2> =
        ofList (foldBack (fun item items -> match chooser item with Some item' -> item' :: items | None -> items) q [])

    /// O(n). Append one deque to another.
    let append (q: FDeque<'T>) (q2: FDeque<'T>) =
        FDeque<'T>(q.front, q2.rBack @ List.rev q2.front @ q.rBack, q.Length + q2.Length)

    /// O(n). Concat implemented in terms of seq (to save some development time).
    let concat (q: FDeque<'T seq>) = Seq.concat q |> ofSeq

[<AutoOpen>]
module FDequeOperators =

    /// FDeque pattern matching.
    let (|EmptyFDeque|NonEmptyFDeque|) (q : 'a FDeque) =
        if q.IsEmpty
        then EmptyFDeque
        else NonEmptyFDeque q