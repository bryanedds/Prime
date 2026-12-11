// Prime - A PRIMitivEs code library.
// Copyright (C) Bryan Edds.

namespace Prime
open System
open System.Collections
open System.Collections.Generic
open System.Threading

/// The tail buffer of an FStack, holding up to 32 items past its trie. It's shared by the FStacks that grew from one
/// another so that conjoining onto the newest of them claims its next free slot in place rather than copying it, while
/// each FStack sees only the slots within its own tail count.
[<Sealed>]
type internal 'a FStackTail =
    val Items : 'a array
    val mutable Claimed : int // the number of slots claimed by the newest FStack sharing this tail
    new (items, claimed) = { Items = items; Claimed = claimed }

/// Operations on the trie of an FStack; a 32-way tree of nodes whose leaves each hold 32 items, updated by copying
/// only the nodes on the path to what changes.
[<RequireQualifiedAccess>]
module internal FStackTrie =

    /// Get the leaf holding the item at the given index.
    let leafFor<'a> (index : int) (shift : int) (root : obj array) =
        let mutable node = root :> obj
        let mutable level = shift
        while level > 0 do
            node <- (node :?> obj array)[(index >>> level) &&& 31]
            level <- level - 5
        node :?> 'a array

    /// Make a path of single-child nodes from the given level down to the given leaf.
    let rec newPath level (leaf : obj) : obj =
        if level = 0 then leaf else box [|newPath (level - 5) leaf|]

    /// Push a full leaf whose last item has the given index into the trie under the given node, copying the nodes on
    /// its path.
    let rec pushLeaf lastIndex level (node : obj array) (leaf : obj) : obj array =
        let subindex = (lastIndex >>> level) &&& 31
        let node' = Array.zeroCreate (max node.Length (inc subindex))
        Array.blit node 0 node' 0 node.Length
        node'[subindex] <-
            if level = 5 then leaf
            elif subindex < node.Length then box (pushLeaf lastIndex (level - 5) (node[subindex] :?> obj array) leaf)
            else newPath (level - 5) leaf
        node'

    /// Pop the leaf whose last item has the given index from the trie under the given node, copying the nodes on its
    /// path, returning an empty node when none remains.
    let rec popLeaf lastIndex level (node : obj array) : obj array =
        let subindex = (lastIndex >>> level) &&& 31
        if level > 5 then
            let child = popLeaf lastIndex (level - 5) (node[subindex] :?> obj array)
            if child.Length = 0 then Array.sub node 0 subindex
            else
                let node' = Array.copy node
                node'[subindex] <- box child
                node'
        else Array.sub node 0 subindex

    /// Replace the item at the given index in the trie under the given node, copying the nodes on its path.
    let rec replaceAt<'a> level (node : obj array) index (item : 'a) : obj array =
        let subindex = (index >>> level) &&& 31
        let node' = Array.copy node
        if level = 5 then
            let leaf = Array.copy (node[subindex] :?> 'a array)
            leaf[index &&& 31] <- item
            node'[subindex] <- box leaf
        else node'[subindex] <- box (replaceAt (level - 5) (node[subindex] :?> obj array) index item)
        node'

/// An enumerator for FStack.
type 'a FStackEnumerator internal (root : obj array, shift : int, trieCount : int, tail : 'a array, tailCount : int) =

    let mutable index = -1
    let mutable items = Unchecked.defaultof<'a array> // the leaf or tail holding the current item

    member this.MoveNext () =
        index <- inc index
        if index < trieCount then
            if index &&& 31 = 0 then items <- FStackTrie.leafFor<'a> index shift root
            true
        elif index < trieCount + tailCount then
            if index = trieCount then items <- tail
            true
        else false

    member this.Current =
        items[index &&& 31] // NOTE: since trie count is a multiple of 32, this also indexes the tail.

    member this.Reset () =
        index <- -1
        items <- Unchecked.defaultof<'a array>

    member this.Dispose () = ()

    interface 'a IEnumerator with
        member this.MoveNext () = this.MoveNext ()
        member this.Current = this.Current
        member this.Current = this.Current :> obj
        member this.Reset () = this.Reset ()
        member this.Dispose () = this.Dispose ()

[<RequireQualifiedAccess>]
module FStack =

    /// A functional stack with fast iteration, amortized constant-time conj, and logarithmic-time replacement.
    /// Items live in a 32-way trie of full leaves followed by a tail of up to 32 items. Conjoining onto the newest
    /// FStack grown from another claims the next slot of their shared tail in place, so linear use copies nothing
    /// until the tail fills and joins the trie, while conjoining onto an older FStack copies only its tail.
    /// NOTE: not supported by SymbolicConverter.
    type [<CustomEquality; NoComparison; DefaultValue "[]">] 'a FStack =
        private
            { Root : obj array
              Shift : int
              TrieCount : int // always a multiple of 32
              Tail : 'a FStackTail
              TailCount : int }

        interface 'a IEnumerable with
            member this.GetEnumerator () = new FStackEnumerator<'a> (this.Root, this.Shift, this.TrieCount, this.Tail.Items, this.TailCount) :> 'a IEnumerator
            member this.GetEnumerator () = new FStackEnumerator<'a> (this.Root, this.Shift, this.TrieCount, this.Tail.Items, this.TailCount) :> IEnumerator

        override this.Equals that =
            match that with
            | :? ('a FStack) as that ->
                if refEq this that then true
                elif this.Length <> that.Length then false
                else
                    let mutable equal = true
                    let mutable i = 0
                    while equal && i < this.Length do
                        equal <- Unchecked.equals this[i] that[i]
                        i <- inc i
                    equal
            | _ -> false

        override this.GetHashCode () =
            let mutable hash = 1
            for i in 0 .. dec this.Length do hash <- 31 * hash + Unchecked.hash this[i]
            hash

        member this.Length =
            this.TrieCount + this.TailCount

        member this.IsEmpty =
            this.Length = 0

        member this.NotEmpty =
            this.Length <> 0

        member this.Item with get index =
            if index >= 0 && index < this.Length then
                if index >= this.TrieCount
                then this.Tail.Items[index - this.TrieCount]
                else (FStackTrie.leafFor<'a> index this.Shift this.Root)[index &&& 31]
            else raise (IndexOutOfRangeException "Cannot index outside of FStack's range.")

        member this.GetEnumerator () =
            new FStackEnumerator<'a> (this.Root, this.Shift, this.TrieCount, this.Tail.Items, this.TailCount)

    /// The empty FStack.
    let empty<'a> : 'a FStack =
        { Root = [||]; Shift = 5; TrieCount = 0; Tail = FStackTail ([||], 0); TailCount = 0 }

    /// The number of elements in an FStack.
    let length (stack : 'a FStack) =
        stack.Length

    /// Check that an FStack has no elements.
    let isEmpty stack =
        length stack = 0

    /// Check that an FStack has one or more elements.
    let notEmpty stack =
        length stack <> 0

    /// Add an element to the end of an FStack.
    let conj (a : 'a) (stack : 'a FStack) =
        let tail = stack.Tail
        let tailCount = stack.TailCount
        if tailCount < 32 then

            // claim the tail's next slot in place when this is the newest FStack sharing it and it has room
            if  tailCount < tail.Items.Length &&
                Interlocked.CompareExchange (&tail.Claimed, inc tailCount, tailCount) = tailCount then
                tail.Items[tailCount] <- a
                { stack with TailCount = inc tailCount }

            // otherwise copy the tail into one with room to grow
            else
                let items = Array.zeroCreate (min 32 (max 4 (tailCount * 2)))
                Array.blit tail.Items 0 items 0 tailCount
                items[tailCount] <- a
                { stack with Tail = FStackTail (items, inc tailCount); TailCount = inc tailCount }

        // push the full tail into the trie as a leaf, growing the trie a level when its root is full, then start a new
        // tail with the item
        // NOTE: a full tail's slots are all claimed, so it's never written to again once it's a leaf.
        else
            let leaf = box tail.Items
            let struct (root, shift) =
                if ((stack.TrieCount + 32) >>> 5) > (1 <<< stack.Shift)
                then struct ([|box stack.Root; FStackTrie.newPath stack.Shift leaf|], stack.Shift + 5)
                else struct (FStackTrie.pushLeaf (stack.TrieCount + 31) stack.Shift stack.Root leaf, stack.Shift)
            let items = Array.zeroCreate 4
            items[0] <- a
            { Root = root; Shift = shift; TrieCount = stack.TrieCount + 32; Tail = FStackTail (items, 1); TailCount = 1 }

    /// Add a sequence of elements to the end of an FStack.
    let conjMany (items : 'a seq) stack =
        Seq.fold (fun stack item -> conj item stack) stack items

    /// Make an FStack from a sequence of values.
    let ofSeq (seq : 'a seq) =
        conjMany seq empty

    /// Make an FStack from a list of values.
    let ofList (lst : 'a list) =
        List.fold (fun stack item -> conj item stack) empty lst

    /// Make an FStack from an array of values.
    let ofArray (arr : 'a array) =
        Array.fold (fun stack item -> conj item stack) empty arr

    /// Convert an FStack to a seq.
    let toSeq (stack : 'a FStack) =
        stack :> 'a seq

    /// Convert an FStack to an array.
    let toArray (stack : 'a FStack) =
        let arr = Array.zeroCreate stack.Length
        let mutable i = 0
        let enr = stack.GetEnumerator ()
        while enr.MoveNext () do
            arr[i] <- enr.Current
            i <- inc i
        arr

    /// Convert an FStack to a list.
    let toList (stack : 'a FStack) =
        stack |> toArray |> List.ofArray

    /// Fold over the elements of an FStack.
    let fold (f : 'a -> 'b -> 'a) s (stack : 'b FStack) =
        let mutable s = s
        let enr = stack.GetEnumerator ()
        while enr.MoveNext () do s <- f s enr.Current
        s

    /// Iterate over the elements of an FStack with an action.
    let iter action (stack : 'a FStack) =
        let enr = stack.GetEnumerator ()
        while enr.MoveNext () do action enr.Current

    /// Map over the elements of an FStack.
    let map f (stack : 'a FStack) =
        fold (fun stack' a -> conj (f a) stack') empty stack

    /// Filter the elements of an FStack.
    let filter f (stack : 'a FStack) =
        fold (fun stack' a -> if f a then conj a stack' else stack') empty stack

    /// Get the first element of an FStack or raise an IndexOutOfRangeException.
    let head (stack : 'a FStack) =
        stack[0]

    /// Get the first element of an FStack or None.
    let tryHead (stack : 'a FStack) =
        if stack.Length <> 0
        then Some stack[0]
        else None

    /// Remove all elements from an FStack that satisfy the given predicate.
    let remove pred stack =
        filter (pred >> not) stack

    /// Remove an element at the given index or raise IndexOutOfRangeException.
    /// Linear time complexity.
    let removeAt index (stack : 'a FStack) =
        if index < 0 || index >= stack.Length then raise (IndexOutOfRangeException "Cannot index outside of FStack's range.")
        let enr = stack.GetEnumerator ()
        let mutable stack' = empty
        let mutable i = 0
        while enr.MoveNext () do
            if i <> index then stack' <- conj enr.Current stack'
            i <- inc i
        stack'

    /// Replace all elements from an FStack that satisfy the given predicate with the given value.
    let replace pred replacement stack =
        map (fun a -> if pred a then replacement else a) stack

    /// Replace an element at the given index with the given value or raise IndexOutOfRangeException.
    /// Logarithmic time complexity.
    let replaceAt index (replacement : 'a) (stack : 'a FStack) =
        if index < 0 || index >= stack.Length then raise (IndexOutOfRangeException "Cannot index outside of FStack's range.")
        elif index >= stack.TrieCount then
            let items = Array.zeroCreate stack.Tail.Items.Length
            Array.blit stack.Tail.Items 0 items 0 stack.TailCount
            items[index - stack.TrieCount] <- replacement
            { stack with Tail = FStackTail (items, stack.TailCount) }
        else { stack with Root = FStackTrie.replaceAt stack.Shift stack.Root index replacement }

    /// Attempt to find the element in an FStack that satisfies the given predicate.
    let tryFind pred (stack : 'a FStack) =
        let enr = stack.GetEnumerator ()
        let mutable found = None
        while found.IsNone && enr.MoveNext () do
            let a = enr.Current
            if pred a then found <- Some a
        found

    /// Find the element in an FStack that satisfies the given predicate or raise ArgumentException.
    let find pred stack =
        Option.get (tryFind pred stack)

    /// Index the FStack at the given 'a offset or return None.
    let tryIndex index (stack : 'a FStack) =
        if index >= 0 && index < stack.Length
        then Some stack[index]
        else None

    /// Index the FStack at the given 'a offset or raise IndexOutOfRangeException.
    let index i (stack : 'a FStack) =
        stack[i]

    /// Attempt to pop an element off the given FStack.
    let tryUnconj (stack : 'a FStack) =
        if stack.Length = 0 then None
        elif stack.TailCount > 0 then Some { stack with TailCount = dec stack.TailCount }
        else

            // make the trie's last leaf the tail, less its last item, shrinking the trie a level when its root is left
            // with a single child
            // NOTE: the leaf's slots are all claimed, so it's copied rather than written to when conjoined onto.
            let lastIndex = stack.TrieCount - 1
            let leaf = FStackTrie.leafFor<'a> lastIndex stack.Shift stack.Root
            let root = FStackTrie.popLeaf lastIndex stack.Shift stack.Root
            let struct (root, shift) =
                if stack.Shift > 5 && root.Length = 1
                then struct (root[0] :?> obj array, stack.Shift - 5)
                else struct (root, stack.Shift)
            Some { Root = root; Shift = shift; TrieCount = stack.TrieCount - 32; Tail = FStackTail (leaf, 32); TailCount = 31 }

    /// Attempt to pop an element off the given FStack or raise InvalidOperationException.
    let unconj stack =
        match tryUnconj stack with
        | Some stack -> stack
        | None -> raise (InvalidOperationException "Cannot unconj an empty FStack.")

    /// Check that an FStack contains the given item.
    let contains item (stack : 'a FStack) =
        let enr = stack.GetEnumerator ()
        let mutable found = false
        while not found && enr.MoveNext () do
            found <- enr.Current = item
        found

    /// Make an FStack with a single element.
    let singleton a =
        conj a empty

/// A functional stack with fast iteration, amortized constant-time conj, and logarithmic-time replacement.
/// NOTE: not supported by SymbolicConverter.
type 'a FStack = 'a FStack.FStack

[<AutoOpen>]
module FStackOperators =

    /// FStack pattern matching.
    let (|EmptyFStack|NonEmptyFStack|) (stack : 'a FStack) =
        if stack.IsEmpty
        then EmptyFStack
        else NonEmptyFStack stack