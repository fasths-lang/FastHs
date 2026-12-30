; A nonempty cons has span zero. Arrays encode twice their signed length.
; An odd span identifies a forward prefix starting at the allocation base.
%fast.list = type { ptr, i64 }
%fast.array = type { i64, i64, i64 } ; used, capacity, allocating region depth
@fast_rt_region_depth = external global i64
declare ptr @fast_rt_list_grow(ptr, ptr, i64, i64) cold nounwind
declare void @fast_rt_list_reverse(ptr, ptr, i64) nounwind
declare void @fast_rt_list_append(ptr, ptr, ptr, i64) nounwind
declare void @fast_rt_list_concat_n(ptr, ptr, i64, i64) nounwind
declare void @fast_rt_list_concat(ptr, ptr, i64) nounwind
declare void @fast_rt_list_alloc(ptr, i64, i64) cold nounwind
declare i64 @fast_rt_try_zip_int(ptr, i64, ptr, i64, ptr, i64, i64, i64, i64, i64) nounwind
declare i64 @fast_rt_try_affine_int(ptr, i64, ptr, i64, ptr, i64, i64, i64, i64, i64, i64, i64, i64, i64, i64) nounwind
declare i64 @fast_rt_block_rows(i64) nounwind
declare i64 @fast_rt_reduce_int(ptr, i64, i64) nounwind
declare void @fast_rt_str_to_chars(ptr, ptr, i64) nounwind
declare void @fast_rt_str_from_chars(ptr, ptr) nounwind

define internal %fast.list @fh_list_tail(%fast.list %xs, i64 %stride, i64 %tailOffset) alwaysinline nounwind {
  %head = extractvalue %fast.list %xs, 0
  %span = extractvalue %fast.list %xs, 1
  %node = icmp eq i64 %span, 0
  br i1 %node, label %linked, label %packed
linked:
  %field = getelementptr inbounds i8, ptr %head, i64 %tailOffset
  %tail = load %fast.list, ptr %field
  ret %fast.list %tail
packed:
  %n = ashr i64 %span, 1
  %forward = icmp sgt i64 %n, 0
  %negStride = sub i64 0, %stride
  %step = select i1 %forward, i64 %stride, i64 %negStride
  %next = getelementptr i8, ptr %head, i64 %step
  %delta = select i1 %forward, i64 -1, i64 1
  %remaining = add i64 %n, %delta
  %done = icmp eq i64 %remaining, 0
  %base = select i1 %done, ptr null, ptr %next
  %encoded = shl i64 %remaining, 1
  %v = insertvalue %fast.list poison, ptr %base, 0
  %result = insertvalue %fast.list %v, i64 %encoded, 1
  ret %fast.list %result
}

; Only the unshared next slot of a prefix in the current region is writable.
define internal ptr @fh_list_snoc(ptr %out, ptr %input, i64 %stride, i64 %hint) alwaysinline nounwind {
  %xs = load %fast.list, ptr %input
  %base = extractvalue %fast.list %xs, 0
  %span = extractvalue %fast.list %xs, 1
  %prefix = trunc i64 %span to i1
  br i1 %prefix, label %array, label %grow
array:
  %end = lshr i64 %span, 1
  %header = getelementptr inbounds %fast.array, ptr %base, i64 -1
  %capaddr = getelementptr inbounds %fast.array, ptr %header, i32 0, i32 1
  %owneraddr = getelementptr inbounds %fast.array, ptr %header, i32 0, i32 2
  %used = load i64, ptr %header
  %cap = load i64, ptr %capaddr
  %owner = load i64, ptr %owneraddr
  %region = load i64, ptr @fast_rt_region_depth
  %frontier = icmp eq i64 %end, %used
  %space = icmp ult i64 %end, %cap
  %local = icmp eq i64 %owner, %region
  %room = and i1 %frontier, %space
  %extend = and i1 %room, %local
  br i1 %extend, label %append, label %grow
append:
  %next = add i64 %end, 1
  store i64 %next, ptr %header
  %encoded = add i64 %span, 2
  %result = insertvalue %fast.list %xs, i64 %encoded, 1
  store %fast.list %result, ptr %out
  %offset = mul i64 %end, %stride
  %slot = getelementptr inbounds i8, ptr %base, i64 %offset
  ret ptr %slot
grow:
  %new = call ptr @fast_rt_list_grow(ptr %out, ptr %input, i64 %stride, i64 %hint)
  ret ptr %new
}

; Caller-owned return storage starts with { deferred region bytes, frame bytes }.
; A nonnegative balance is private to a suffix free of cursor observations.
; Before ordinary growth, charge all skipped allocations exactly once. A
; detached buffer still holds live data and may never be reused in this scope.
define internal void @fh_buffer_detach(ptr %dst, i64 %debt) alwaysinline nounwind {
entry:
  %live = icmp sgt i64 %debt, 0
  br i1 %live, label %charge, label %retire
charge:
  %reserved = call ptr @fh_alloc(i64 %debt)
  br label %retire
retire:
  store i64 -1, ptr %dst, align 8
  ret void
}

; Check actual target strides against both storage limits. No access to
; uncommitted pool pages is required on hosts with a lazy arena.
define internal i1 @fh_buffer_fits(ptr %dst, i64 %required, i64 %charge) alwaysinline nounwind {
  %limit = getelementptr inbounds i8, ptr %dst, i64 8
  %bytes = load i64, ptr %limit, align 8
  %space = icmp ule i64 %required, %bytes
  %cur = load ptr, ptr @fast_rt_cur_ptr
  %end = load ptr, ptr @fast_rt_cur_end
  %c = ptrtoint ptr %cur to i64
  %e = ptrtoint ptr %end to i64
  %remaining = sub i64 %e, %c
  %room = icmp ule i64 %charge, %remaining
  %fits = and i1 %space, %room
  ret i1 %fits
}

; Linked nodes keep their representation and occupy distinct aligned slots.
define internal ptr @fh_cons_into(ptr %dst, i64 %stride) alwaysinline nounwind {
entry:
  %present = icmp ne ptr %dst, null
  br i1 %present, label %inspect, label %slow
inspect:
  %debt = load i64, ptr %dst, align 8
  %active = icmp sge i64 %debt, 0
  br i1 %active, label %reserve, label %slow
reserve:
  %rounded = add i64 %stride, 7
  %size = and i64 %rounded, -8
  %next = add i64 %debt, %size
  %total = add i64 %next, 16
  %ok = call i1 @fh_buffer_fits(ptr %dst, i64 %total, i64 %next)
  br i1 %ok, label %write, label %detach
write:
  store i64 %next, ptr %dst, align 8
  %offset = add i64 %debt, 16
  %slot = getelementptr inbounds i8, ptr %dst, i64 %offset
  ret ptr %slot
detach:
  call void @fh_buffer_detach(ptr %dst, i64 %debt)
  br label %slow
slow:
  %fallback = call ptr @fh_alloc(i64 %stride)
  ret ptr %fallback
}

; Grow an unshared prefix in place. Keep the standard header and odd span
; so old prefixes, slices and post-detachment appends use ordinary rules.
; Only a zero-hint builder can start here. The caller writes the new element.
define internal ptr @fh_list_into(ptr %dst, ptr %out, ptr %input, i64 %stride, i64 %hint) alwaysinline nounwind {
entry:
  %present = icmp ne ptr %dst, null
  br i1 %present, label %inspect, label %slow
inspect:
  %debt = load i64, ptr %dst, align 8
  %active = icmp sge i64 %debt, 0
  br i1 %active, label %classify, label %slow
classify:
  %xs = load %fast.list, ptr %input
  %base = extractvalue %fast.list %xs, 0
  %span = extractvalue %fast.list %xs, 1
  %header = getelementptr inbounds i8, ptr %dst, i64 16
  %capaddr = getelementptr inbounds i8, ptr %dst, i64 24
  %data = getelementptr inbounds i8, ptr %dst, i64 40
  %free = icmp eq i64 %debt, 0
  br i1 %free, label %start, label %extend
start:
  %nil = icmp eq ptr %base, null
  %zero = icmp eq i64 %span, 0
  %empty = and i1 %nil, %zero
  %default = icmp eq i64 %hint, 0
  %fresh = and i1 %empty, %default
  br i1 %fresh, label %reserve, label %detach
extend:
  %used = load i64, ptr %header, align 8
  %cap = load i64, ptr %capaddr, align 8
  %same = icmp eq ptr %base, %data
  %twice = shl i64 %used, 1
  %expected = or i64 %twice, 1
  %latest = icmp eq i64 %span, %expected
  %unique = and i1 %same, %latest
  br i1 %unique, label %check, label %detach
check:
  %full = icmp eq i64 %used, %cap
  br i1 %full, label %reserve, label %write
reserve:
  %capacity = phi i64 [ 1, %start ], [ %twice, %check ]
  %payload = mul i64 %capacity, %stride
  %total = add i64 %payload, 40
  %rounded = add i64 %payload, 31
  %bytes = and i64 %rounded, -8
  %next = add i64 %debt, %bytes
  %ok = call i1 @fh_buffer_fits(ptr %dst, i64 %total, i64 %next)
  br i1 %ok, label %resize, label %detach
resize:
  store i64 %next, ptr %dst, align 8
  store i64 %capacity, ptr %capaddr, align 8
  %owner = getelementptr inbounds i8, ptr %dst, i64 32
  %depth = load i64, ptr @fast_rt_region_depth
  store i64 %depth, ptr %owner, align 8
  br label %write
write:
  %length = lshr i64 %span, 1
  %count = add i64 %length, 1
  store i64 %count, ptr %header, align 8
  %double = shl i64 %count, 1
  %encoded = or i64 %double, 1
  %view = insertvalue %fast.list poison, ptr %data, 0
  %result = insertvalue %fast.list %view, i64 %encoded, 1
  store %fast.list %result, ptr %out
  %offset = mul i64 %length, %stride
  %slot = getelementptr inbounds i8, ptr %data, i64 %offset
  ret ptr %slot
detach:
  call void @fh_buffer_detach(ptr %dst, i64 %debt)
  br label %slow
slow:
  %fallback = call ptr @fh_list_snoc(ptr %out, ptr %input, i64 %stride, i64 %hint)
  ret ptr %fallback
}

; Compiler-internal. Requires 0 <= i < abs(signed span).
define internal ptr @fh_packed_known(%fast.list %xs, i64 %i, i64 %stride) alwaysinline nounwind {
  %span = extractvalue %fast.list %xs, 1
  %back = icmp slt i64 %span, 0
  %head = extractvalue %fast.list %xs, 0
  %negativeIndex = sub i64 0, %i
  %index = select i1 %back, i64 %negativeIndex, i64 %i
  %offset = mul i64 %index, %stride
  %slot = getelementptr inbounds i8, ptr %head, i64 %offset
  ret ptr %slot
}

; Checked fast path for dst[dr*n+j] += scale * src[sr*n+j], j in [first,n).
; Forward slices only. Validate both complete spans before accessing memory.
; Ordinary wrapping index arithmetic matches the scalar code. Do not assume
; noalias: overlapping rows must retain the original sequential semantics.
define internal i1 @fh_try_row_madd(%fast.list %dst, %fast.list %src, i64 %dr, i64 %sr, i64 %n, i64 %first, double %scale) alwaysinline nounwind {
entry:
  %nonnegative = icmp sge i64 %first, 0
  %nonempty = icmp slt i64 %first, %n
  %range = and i1 %nonnegative, %nonempty
  %len = sub i64 %n, %first
  %dspan = extractvalue %fast.list %dst, 1
  %sspan = extractvalue %fast.list %src, 1
  %dc = ashr i64 %dspan, 1
  %sc = ashr i64 %sspan, 1
  %droom = icmp sge i64 %dc, %len
  %sroom = icmp sge i64 %sc, %len
  %room = and i1 %droom, %sroom
  %dbase = mul i64 %dr, %n
  %sbase = mul i64 %sr, %n
  %dstart = add i64 %dbase, %first
  %sstart = add i64 %sbase, %first
  %dmax = sub i64 %dc, %len
  %smax = sub i64 %sc, %len
  %dvalid = icmp ule i64 %dstart, %dmax
  %svalid = icmp ule i64 %sstart, %smax
  %valid = and i1 %dvalid, %svalid
  %fits = and i1 %range, %room
  %ok = and i1 %fits, %valid
  br i1 %ok, label %start, label %fallback
fallback:
  ret i1 false
start:
  %dp = extractvalue %fast.list %dst, 0
  %sp = extractvalue %fast.list %src, 0
  br label %loop
loop:
  %i = phi i64 [ 0, %start ], [ %next, %loop ]
  %di = add i64 %dstart, %i
  %si = add i64 %sstart, %i
  %d = getelementptr inbounds double, ptr %dp, i64 %di
  %s = getelementptr inbounds double, ptr %sp, i64 %si
  %old = load double, ptr %d
  %x = load double, ptr %s
  %p = fmul double %scale, %x
  %v = fadd double %old, %p
  store double %v, ptr %d
  %next = add i64 %i, 1
  %done = icmp eq i64 %next, %len
  br i1 %done, label %exit, label %loop
exit:
  ret i1 true
}

; Accumulate one output row in panels of four consecutive reduction terms.
; Return the first unprocessed term. The caller keeps the checked scalar
; loop for short rows, invalid views, overlap and the last zero to three terms.
define internal i64 @fh_try_panel_madd(%fast.list %dst, %fast.list %lhs, %fast.list %rhs, i64 %r, i64 %k, i64 %n, i64 %first) alwaysinline nounwind {
  %next = call i64 @fh_madd_panels(%fast.list %dst, %fast.list %lhs, %fast.list %rhs, i64 %r, i64 %r, i64 %k, i64 %n, i64 %first)
  ret i64 %next
}

; Complete strips can be shared across independent rows. For an incomplete
; final panel retain the existing per-row implementation with its scalar tail.
define internal i64 @fh_try_matrix_madd(%fast.list %dst, %fast.list %lhs, %fast.list %rhs, i64 %firstrow, i64 %m, i64 %k, i64 %n) alwaysinline nounwind {
entry:
  %start = icmp sge i64 %firstrow, 0
  %more = icmp slt i64 %firstrow, %m
  %tail = and i64 %k, 3
  %full = icmp eq i64 %tail, 0
  %positive = icmp sgt i64 %k, 0
  %rows = and i1 %start, %more
  %depth = and i1 %positive, %full
  %try = and i1 %rows, %depth
  br i1 %try, label %run, label %reject
run:
  %lastrow = sub i64 %m, 1
  %end = call i64 @fh_madd_panels(%fast.list %dst, %fast.list %lhs, %fast.list %rhs, i64 %firstrow, i64 %lastrow, i64 %k, i64 %n, i64 0)
  %done = icmp eq i64 %end, %k
  %next = select i1 %done, i64 %m, i64 %firstrow
  ret i64 %next
reject:
  ret i64 %firstrow
}

; Both callers guarantee 0 <= firstrow <= r whenever the dimension guard
; succeeds. Check the entire destination and all input rows before writing.
define internal i64 @fh_madd_panels(%fast.list %dst, %fast.list %lhs, %fast.list %rhs, i64 %firstrow, i64 %r, i64 %k, i64 %n, i64 %first) alwaysinline nounwind {
entry:
  ; Dimensions below 2^30 keep element counts below 2^60 and bytes below 2^63.
  %dims = or i64 %r, %k
  %all = or i64 %dims, %n
  %small = icmp ult i64 %all, 1073741824
  %wide = icmp sge i64 %n, 4
  %begin = icmp ult i64 %first, %k
  %left = sub i64 %k, %first
  %terms = and i64 %left, -4
  %full = icmp sgt i64 %terms, 0
  %valid0 = and i1 %small, %wide
  %valid1 = and i1 %begin, %full
  %valid = and i1 %valid0, %valid1
  br i1 %valid, label %spans, label %reject
spans:
  %rows = add i64 %r, 1
  %ac = mul i64 %rows, %k
  %bc = mul i64 %k, %n
  %cc = mul i64 %rows, %n
  %as = extractvalue %fast.list %lhs, 1
  %bs = extractvalue %fast.list %rhs, 1
  %cs = extractvalue %fast.list %dst, 1
  %al = ashr i64 %as, 1
  %bl = ashr i64 %bs, 1
  %cl = ashr i64 %cs, 1
  %afit = icmp sge i64 %al, %ac
  %bfit = icmp sge i64 %bl, %bc
  %cfit = icmp sge i64 %cl, %cc
  %abfit = and i1 %afit, %bfit
  %fit = and i1 %abfit, %cfit
  br i1 %fit, label %alias, label %reject
alias:
  %ap = extractvalue %fast.list %lhs, 0
  %bp = extractvalue %fast.list %rhs, 0
  %cp = extractvalue %fast.list %dst, 0
  %a = ptrtoint ptr %ap to i64
  %b = ptrtoint ptr %bp to i64
  %c = ptrtoint ptr %cp to i64
  %abytes = shl i64 %ac, 3
  %bbytes = shl i64 %bc, 3
  %cbytes = shl i64 %cc, 3
  ; Two unsigned differences avoid forming one-past addresses.
  %ca = sub i64 %c, %a
  %cb = sub i64 %c, %b
  %acdiff = sub i64 %a, %c
  %bcdiff = sub i64 %b, %c
  %caok = icmp uge i64 %ca, %abytes
  %cbok = icmp uge i64 %cb, %bbytes
  %acok = icmp uge i64 %acdiff, %cbytes
  %bcok = icmp uge i64 %bcdiff, %cbytes
  %freea = and i1 %caok, %acok
  %freeb = and i1 %cbok, %bcok
  %safe = and i1 %freea, %freeb
  br i1 %safe, label %start, label %reject
reject:
  ret i64 %first
start:
  %end = add i64 %first, %terms
  %single = icmp eq i64 %firstrow, %r
  br label %strip
strip:
  %base = phi i64 [ %first, %start ], [ %stop, %nextstrip ]
  %limit = add i64 %base, 64
  %tail = icmp uge i64 %limit, %end
  %final = or i1 %single, %tail
  %stop = select i1 %final, i64 %end, i64 %limit
  br label %eachrow
eachrow:
  %i = phi i64 [ %firstrow, %strip ], [ %nexti, %nextrow ]
  %ar = mul i64 %i, %k
  %cr = mul i64 %i, %n
  %row = getelementptr inbounds double, ptr %cp, i64 %cr
  br label %panel
panel:
  %p = phi i64 [ %base, %eachrow ], [ %nextp, %advance ]
  %ai = add i64 %ar, %p
  %a0 = getelementptr inbounds double, ptr %ap, i64 %ai
  %a1 = getelementptr inbounds double, ptr %a0, i64 1
  %a2 = getelementptr inbounds double, ptr %a0, i64 2
  %a3 = getelementptr inbounds double, ptr %a0, i64 3
  %x0 = load double, ptr %a0
  %x1 = load double, ptr %a1
  %x2 = load double, ptr %a2
  %x3 = load double, ptr %a3
  %bi = mul i64 %p, %n
  %b0 = getelementptr inbounds double, ptr %bp, i64 %bi
  %b1 = getelementptr inbounds double, ptr %b0, i64 %n
  %b2 = getelementptr inbounds double, ptr %b1, i64 %n
  %b3 = getelementptr inbounds double, ptr %b2, i64 %n
  br label %column
column:
  %j = phi i64 [ 0, %panel ], [ %nextj, %column ]
  %d = getelementptr inbounds double, ptr %row, i64 %j
  %s0 = getelementptr inbounds double, ptr %b0, i64 %j
  %s1 = getelementptr inbounds double, ptr %b1, i64 %j
  %s2 = getelementptr inbounds double, ptr %b2, i64 %j
  %s3 = getelementptr inbounds double, ptr %b3, i64 %j
  %old = load double, ptr %d
  %y0 = load double, ptr %s0
  %y1 = load double, ptr %s1
  %y2 = load double, ptr %s2
  %y3 = load double, ptr %s3
  %t0 = fmul double %x0, %y0
  %t1 = fmul double %x1, %y1
  %t2 = fmul double %x2, %y2
  %t3 = fmul double %x3, %y3
  %v0 = fadd double %old, %t0
  %v1 = fadd double %v0, %t1
  %v2 = fadd double %v1, %t2
  %v3 = fadd double %v2, %t3
  store double %v3, ptr %d
  %nextj = add i64 %j, 1
  %last = icmp eq i64 %nextj, %n
  br i1 %last, label %advance, label %column
advance:
  %nextp = add i64 %p, 4
  %done = icmp eq i64 %nextp, %stop
  br i1 %done, label %nextrow, label %panel
nextrow:
  %nexti = add i64 %i, 1
  %lastrow = icmp eq i64 %i, %r
  br i1 %lastrow, label %nextstrip, label %eachrow
nextstrip:
  br i1 %final, label %exit, label %strip
exit:
  ret i64 %end
}

; Search only nonempty forward subranges. A rejected view has no reads.
; The signed span bounds both indices by 2^62-1, so lo+hi is exact.
define internal i64 @fh_try_partition(%fast.list %xs, i64 %key, i64 %first, i64 %end, i1 %upper) alwaysinline nounwind {
entry:
  %span = extractvalue %fast.list %xs, 1
  %n = ashr i64 %span, 1
  %start = icmp sge i64 %first, 0
  %nonempty = icmp slt i64 %first, %end
  %fits = icmp sle i64 %end, %n
  %range = and i1 %start, %nonempty
  %valid = and i1 %range, %fits
  br i1 %valid, label %search, label %reject
reject:
  ret i64 -1
search:
  %data = extractvalue %fast.list %xs, 0
  br label %probe
probe:
  %lo = phi i64 [ %first, %search ], [ %newlo, %probe ]
  %hi = phi i64 [ %end, %search ], [ %newhi, %probe ]
  %sum = add i64 %lo, %hi
  %mid = lshr i64 %sum, 1
  %ptr = getelementptr inbounds i64, ptr %data, i64 %mid
  %x = load i64, ptr %ptr
  %lt = icmp slt i64 %x, %key
  %le = icmp sle i64 %x, %key
  %right = select i1 %upper, i1 %le, i1 %lt
  %next = add i64 %mid, 1
  %newlo = select i1 %right, i64 %next, i64 %lo
  %newhi = select i1 %right, i64 %hi, i64 %mid
  %done = icmp eq i64 %newlo, %newhi
  br i1 %done, label %exit, label %probe
exit:
  ret i64 %newlo
}

define internal ptr @fh_packed_at(%fast.list %xs, i64 %i, i64 %stride) alwaysinline nounwind {
  %span = extractvalue %fast.list %xs, 1
  %n = ashr i64 %span, 1
  %back = icmp slt i64 %n, 0
  %neg = sub i64 0, %n
  %count = select i1 %back, i64 %neg, i64 %n
  %ok = icmp ult i64 %i, %count
  br i1 %ok, label %read, label %trap
read:
  %slot = call ptr @fh_packed_known(%fast.list %xs, i64 %i, i64 %stride)
  ret ptr %slot
trap:
  call void @fast_rt_panic(ptr @.list_bounds)
  unreachable
}

define internal %fast.list @fh_list_reverse(%fast.list %xs, i64 %stride) alwaysinline nounwind {
  %in_slot = alloca %fast.list
  %out_slot = alloca %fast.list
  %head = extractvalue %fast.list %xs, 0
  %span = extractvalue %fast.list %xs, 1
  %empty = icmp eq ptr %head, null
  br i1 %empty, label %ret_empty, label %nonempty
ret_empty:
  ret %fast.list zeroinitializer
nonempty:
  %n = ashr i64 %span, 1
  %is_linked = icmp eq i64 %n, 0
  br i1 %is_linked, label %slow, label %packed
packed:
  %fwd = icmp sgt i64 %n, 0
  %m1 = sub i64 %n, 1
  %p1 = add i64 %n, 1
  %steps = select i1 %fwd, i64 %m1, i64 %p1
  %off = mul i64 %steps, %stride
  %last = getelementptr i8, ptr %head, i64 %off
  %neg2n = sub i64 0, %n
  %rspan = shl i64 %neg2n, 1
  %v0 = insertvalue %fast.list poison, ptr %last, 0
  %res = insertvalue %fast.list %v0, i64 %rspan, 1
  ret %fast.list %res
slow:
  store %fast.list %xs, ptr %in_slot
  call void @fast_rt_list_reverse(ptr %out_slot, ptr %in_slot, i64 %stride)
  %rv = load %fast.list, ptr %out_slot
  ret %fast.list %rv
}

define internal %fast.list @fh_list_slice(%fast.list %xs, i64 %off, i64 %len, i64 %stride) alwaysinline nounwind {
  %zero = icmp sle i64 %len, 0
  br i1 %zero, label %ret_empty, label %nonempty
ret_empty:
  ret %fast.list zeroinitializer
nonempty:
  %span = extractvalue %fast.list %xs, 1
  %n = ashr i64 %span, 1
  %back = icmp slt i64 %n, 0
  %neg = sub i64 0, %n
  %count = select i1 %back, i64 %neg, i64 %n
  %ok1 = icmp ule i64 %off, %count
  %rem = sub i64 %count, %off
  %ok2 = icmp ule i64 %len, %rem
  %ok = and i1 %ok1, %ok2
  br i1 %ok, label %do_slice, label %trap
do_slice:
  %head = extractvalue %fast.list %xs, 0
  %neg_off = sub i64 0, %off
  %idx = select i1 %back, i64 %neg_off, i64 %off
  %boff = mul i64 %idx, %stride
  %nhead = getelementptr i8, ptr %head, i64 %boff
  %neg_len = sub i64 0, %len
  %slen = select i1 %back, i64 %neg_len, i64 %len
  %nspan = shl i64 %slen, 1
  %v0 = insertvalue %fast.list poison, ptr %nhead, 0
  %res = insertvalue %fast.list %v0, i64 %nspan, 1
  ret %fast.list %res
trap:
  call void @fast_rt_panic(ptr @.list_bounds)
  unreachable
}

define internal %fast.list @fh_list_append(%fast.list %a, %fast.list %b, i64 %stride) alwaysinline nounwind {
  %sa = alloca %fast.list
  %sb = alloca %fast.list
  %so = alloca %fast.list
  %ha = extractvalue %fast.list %a, 0
  %ea = icmp eq ptr %ha, null
  br i1 %ea, label %ret_b, label %chk_b
ret_b:
  ret %fast.list %b
chk_b:
  %hb = extractvalue %fast.list %b, 0
  %eb = icmp eq ptr %hb, null
  br i1 %eb, label %ret_a, label %do_app
ret_a:
  ret %fast.list %a
do_app:
  store %fast.list %a, ptr %sa
  store %fast.list %b, ptr %sb
  call void @fast_rt_list_append(ptr %so, ptr %sa, ptr %sb, i64 %stride)
  %rv = load %fast.list, ptr %so
  ret %fast.list %rv
}

define internal %fast.list @fh_list_alloc(i64 %n, i64 %stride) alwaysinline nounwind {
  %so = alloca %fast.list
  %le0 = icmp sle i64 %n, 0
  br i1 %le0, label %ret_empty, label %chk_fast
ret_empty:
  ret %fast.list zeroinitializer
chk_fast:
  ; Check both factors before computing the allocation. Oversized strides
  ; must reach list_storage's division guard before any multiplication.
  %small_n = icmp ule i64 %n, 1048576
  %stride_m1 = sub i64 %stride, 1
  %small_stride = icmp ult i64 %stride_m1, 1048576
  %small = and i1 %small_n, %small_stride
  br i1 %small, label %fast, label %slow
fast:
  %elems = mul i64 %n, %stride
  %total = add i64 %elems, 24
  %raw = call ptr @fh_alloc(i64 %total)
  %capaddr = getelementptr inbounds %fast.array, ptr %raw, i32 0, i32 1
  %ownaddr = getelementptr inbounds %fast.array, ptr %raw, i32 0, i32 2
  %depth = load i64, ptr @fast_rt_region_depth
  store i64 %n, ptr %raw
  store i64 %n, ptr %capaddr
  store i64 %depth, ptr %ownaddr
  %data_fast = getelementptr inbounds %fast.array, ptr %raw, i64 1
  br label %done
slow:
  call void @fast_rt_list_alloc(ptr %so, i64 %n, i64 %stride)
  %rv = load %fast.list, ptr %so
  %data_slow = extractvalue %fast.list %rv, 0
  br label %done
done:
  %data = phi ptr [ %data_fast, %fast ], [ %data_slow, %slow ]
  %sh = shl i64 %n, 1
  %sp = or i64 %sh, 1
  %v0 = insertvalue %fast.list poison, ptr %data, 0
  %res = insertvalue %fast.list %v0, i64 %sp, 1
  ret %fast.list %res
}
@.list_bounds = private constant [25 x i8] c"packed list index bounds\00"

; A cons chain is copied once and the second reverse just flips the view.
; Derive the launch count from this very view, never from a user argument.
define internal %fast.list @fh_parallel_pack(%fast.list %xs, i64 %stride) alwaysinline nounwind {
entry:
  %span = extractvalue %fast.list %xs, 1
  %linked = icmp eq i64 %span, 0
  br i1 %linked, label %pack, label %borrow
pack:
  %rev = call %fast.list @fh_list_reverse(%fast.list %xs, i64 %stride)
  %forward = call %fast.list @fh_list_reverse(%fast.list %rev, i64 %stride)
  ret %fast.list %forward
borrow:
  ret %fast.list %xs
}
