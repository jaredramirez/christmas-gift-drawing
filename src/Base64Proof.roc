import star.Fuzz
import star.Solve
import b64.Base64

## Proofs that the link encoder loses nothing, for every possible input
##
## The links use niclas-ahden/roc-base64's `Base64.encode_url`: the URL-safe
## alphabet, with `-` and `_` for 62 and 63, and no padding. Base64 turns each
## three bytes into one 24-bit number and cuts it into four 6-bit indices into
## the 64-letter alphabet; a final one or two bytes are filled out with zero
## bytes and written as two or three characters. Solve proves the arithmetic
## of one chunk for all 2^24 inputs at once and checks the library's encoder
## against it, and the round-trip target fuzzes the library on longer inputs,
## where it switches to SIMD.
Base64Proof := [].{

	## The four indices of a chunk, most significant first
	indices : { b0 : Solve.Uint, b1 : Solve.Uint, b2 : Solve.Uint } -> List(Solve.Uint)
	indices = |{ b0, b1, b2 }| {
		n = b0.to_width(32).shl_wrap(16).bitwise_or(b1.to_width(32).shl_wrap(8)).bitwise_or(b2.to_width(32)).shared()
		[18, 12, 6, 0].map(|shift| n.shr_wrap(shift).bitwise_and(Solve.num(63)))
	}

	## The four indices put back together into one 24-bit number
	reassemble : List(Solve.Uint) -> Solve.Uint
	reassemble = |parts| {
		var $n = Solve.Uint.from_u32(0)
		for part in parts {
			$n = $n.shl_wrap(6).bitwise_or(part)
		}
		$n
	}

	## Every chunk's indices fit the alphabet and put back together give its
	## three bytes. The paired check encodes the proof's edge cases with the
	## compiled library, reads the four characters back with `value_of`, and
	## compares; any other character or length gives a different number.
	chunk_target = Solve.prove_and_check_derived({
		name: "base64-chunk",
		vars: { b0: Solve.u8, b1: Solve.u8, b2: Solve.u8 }.Solve,
		given: |_| Solve.truth(Bool.True),
		symbolic: |v| reassemble(indices(v)),
		claim: |v, out| {
			bytes = v.b0.to_width(32).shl_wrap(16).bitwise_or(v.b1.to_width(32).shl_wrap(8)).bitwise_or(v.b2.to_width(32))
			Solve.all(indices(v).map(|i| i.lt(Solve.num(64))).append(out.eq(bytes)))
		},
		concrete: |v| {
			chars = Base64.encode_url([v.b0.value().to_u8_wrap(), v.b1.value().to_u8_wrap(), v.b2.value().to_u8_wrap()]).to_utf8()
			if chars.len() == 4 {
				chars.fold(0.U64, |acc, c| acc.shl_wrap(6).bitwise_or((value_of(c) ?? 255).to_u64()))
			} else {
				(1.U64).shl_wrap(24)
			}
		},
	})

	## A last single byte is written as two characters: they hold the byte,
	## and the four bits after it are zero, so the text has one reading
	one_byte_target = Solve.prove_target({
		name: "base64-one-byte-tail",
		vars: Solve.map(Solve.u8, |b0| { b0: b0 }),
		claim: |{ b0 }| {
			parts = indices({ b0, b1: Solve.Uint.from_u8(0), b2: Solve.Uint.from_u8(0) })
			match parts {
				[i0, i1, ..] => Solve.all([i0.shl_wrap(2).bitwise_or(i1.shr_wrap(4)).bitwise_and(Solve.num(255)).eq(b0.to_width(32)), i1.bitwise_and(Solve.num(15)).eq(Solve.num(0))])
				_ => Solve.truth(Bool.False)
			}
		},
	})

	## A last pair of bytes is written as three characters: they hold both
	## bytes, and the two bits after them are zero
	two_byte_target = Solve.prove_target({
		name: "base64-two-byte-tail",
		vars: { b0: Solve.u8, b1: Solve.u8 }.Solve,
		claim: |{ b0, b1 }| {
			parts = indices({ b0, b1, b2: Solve.Uint.from_u8(0) })
			match parts {
				[i0, i1, i2, ..] => {
					pair = i0.shl_wrap(10).bitwise_or(i1.shl_wrap(4)).bitwise_or(i2.shr_wrap(2))
					Solve.all([pair.eq(b0.to_width(32).shl_wrap(8).bitwise_or(b1.to_width(32))), i2.bitwise_and(Solve.num(3)).eq(Solve.num(0))])
				}
				_ => Solve.truth(Bool.False)
			}
		},
	})

	## The six bits a URL-safe alphabet character stands for, from RFC 4648
	value_of : U8 -> Try(U8, [Invalid])
	value_of = |c|
		if c >= 'A' and c <= 'Z' {
			Ok(c - 'A')
		} else if c >= 'a' and c <= 'z' {
			Ok(c - 'a' + 26)
		} else if c >= '0' and c <= '9' {
			Ok(c - '0' + 52)
		} else if c == '-' {
			Ok(62)
		} else if c == '_' {
			Ok(63)
		} else {
			Err(Invalid)
		}

	## A plain decoder for unpadded URL-safe base64, written from RFC 4648 and
	## sharing no code with the library. A last group of two or three
	## characters holds one or two bytes.
	decode : Str -> Try(List(U8), [Invalid])
	decode = |text| {
		chars = text.to_utf8()
		if chars.len() % 4 == 1 {
			return Err(Invalid)
		}
		var $out = []
		var $rest = chars
		while !$rest.is_empty() {
			group = $rest.take_first(4)
			$rest = $rest.drop_first(4)
			var $n = 0.U32
			for c in group {
				v = value_of(c)?
				$n = $n.shl_wrap(6).bitwise_or(v.to_u32())
			}
			$n = $n.shl_wrap((6 * (4 - group.len())).to_u8_wrap())
			bytes = [$n.shr_zf_wrap(16).to_u8_wrap(), $n.shr_zf_wrap(8).to_u8_wrap(), $n.to_u8_wrap()]
			$out = $out.concat(bytes.take_first(group.len() - 1))
		}
		Ok($out)
	}

	## Encoding any bytes gives unpadded URL-safe base64 that both this decoder
	## and the library's decode back to them
	round_trip_test : List(U8) -> Fuzz.Outcome
	round_trip_test = |bytes| {
		text = Base64.encode_url(bytes)
		if text.to_utf8().len() == (bytes.len() * 4 + 2) // 3 and decode(text) == Ok(bytes) and Base64.decode_url(text) == Ok(bytes) {
			Fuzz.keep
		} else {
			crash "encoding ${Str.inspect(bytes)} gave ${Str.inspect(text)}, which decodes to ${Str.inspect(Base64.decode_url(text))}"
		}
	}

	round_trip_target = Fuzz.target_with({
		examples: [
			Fuzz.example({ name: "empty", revision: "1", make: || [] }),
			Fuzz.example({ name: "every-tail", revision: "1", make: || [0, 255, 128, 63, 191] }),
			Fuzz.example({ name: "url-safe-characters", revision: "1", make: || [255, 239, 190] }),
		],
		name: "base64-round-trip",
		generator: Fuzz.list(Fuzz.u8, 64),
		test: round_trip_test,
		show: |bytes| Str.inspect(bytes),
	})
}

# The decoder agrees with RFC 4648's test vectors, so the round trip checks something
expect Base64Proof.decode("Zm9vYmE") == Ok("fooba".to_utf8())
expect Base64Proof.decode("Zm9vYg") == Ok("foob".to_utf8())
expect Base64Proof.decode("Zm9vYmFy") == Ok("foobar".to_utf8())
expect Base64Proof.decode("_---") == Ok([255, 239, 190])
expect Base64Proof.decode("Zg==") == Err(Invalid)
expect Base64Proof.decode("/+++") == Err(Invalid)
expect Base64Proof.decode("Zm9vY") == Err(Invalid)
