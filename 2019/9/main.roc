import "./input.txt" as puzzle_input : Str

Ok(parsed_input) = parse_input(puzzle_input)

parse_input : Str -> Try(List(I64), _)
parse_input = |input|
	input.trim().replace_each("\n", "").split_on(",").map_try(I64.from_str)

main! : List(Str) => Try({}, _)
main! = |args| {
	part_one = solve_part_one(args)?
	echo!("Part One: ${part_one.to_str()}\n")

	part_two = solve_part_two(args)?
	echo!("Part Two: ${part_two.to_str()}\n")

	Ok({})
}

solve_part_one : List(Str) -> Try(I64, _)
solve_part_one = |_args| {
	program = parse_input(puzzle_input)?
	machine = Machine.new(program).send([1])
	output = run_until_done(machine)?
	part_one = output.get(0) ? EmptyOutput

	Ok(part_one)
}

expect solve_part_one([]) == Ok(3638931938)

solve_part_two : List(Str) -> Try(I64, _)
solve_part_two = |_args| {
	program = parse_input(puzzle_input)?
	machine = Machine.new(program).send([2])
	output = run_until_done(machine)?
	part_one = output.get(0) ? EmptyOutput

	Ok(part_one)
}

###############

OpCode := [
	Add,
	Multiply,
	Input,
	Output,
	JumpIfTrue,
	JumpIfFalse,
	LessThan,
	Equals,
	AdjustRelativeBase,
	Halt,
].{
	is_eq : _

	parse : Str -> Try(OpCode, _)
	parse = |str| {
		int = U64.from_str(str) ? |_| BadOpCode(str)
		OpCode.from_int(int)
	}

	from_int : U64 -> Try(OpCode, _)
	from_int = |int| match int {
		1 => Ok(Add)
		2 => Ok(Multiply)
		3 => Ok(Input)
		4 => Ok(Output)
		5 => Ok(JumpIfTrue)
		6 => Ok(JumpIfFalse)
		7 => Ok(LessThan)
		8 => Ok(Equals)
		9 => Ok(AdjustRelativeBase)

		99 => Ok(Halt)

		other => Err(InvalidOpCode(other))
	}
}

InstructionHeader := {
	opcode : OpCode,
	modes : (ParamMode, ParamMode, ParamMode),
}.{
	is_eq : _

	parse : U64 -> Try(InstructionHeader, _)
	parse = |int| {
		opcode = int.mod_by(100) |> OpCode.from_int()?
		modes = (
			(int / 100).mod_by(10) |> ParamMode.parse()?,
			(int / 1000).mod_by(10) |> ParamMode.parse()?,
			(int / 10000).mod_by(10) |> ParamMode.parse()?,
		)

		Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Add # 01
		modes = (Position, Position, Position) # 000
		parse(1) == Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Add # 01
		modes = (Immediate, Immediate, Immediate) # 111
		parse(11101) == Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Add # 01
		modes = (Immediate, Position, Position) # 001 right-to-left
		parse(101) == Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Add # 01
		modes = (Position, Position, Immediate) # 100 right-to-left
		parse(10001) == Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Input # 03
		modes = (Relative, Position, Position) # 002 right-to-left
		parse(203) == Ok(InstructionHeader.({ opcode, modes }))
	}

	expect {
		opcode = Input # 03
		modes = (Position, Position, Relative) # 200 right-to-left
		parse(20003) == Ok(InstructionHeader.({ opcode, modes }))
	}
}

Param := [
	Position(U64),
	Immediate(I64),
	Relative(I64),
].{
	parse : I64, ParamMode -> Try(Param, _)
	parse = |int, mode| match mode {
		Immediate => Ok(Immediate(int))
		Position => Ok(Position(int.to_u64_try() ? InvalidPosition))
		Relative => Ok(Relative(int))
	}

	resolve : Param, { program : List(I64), relative_base : I64, .. } -> Try(I64, _)
	resolve = |param, { program, relative_base, .. }| match param {
		Immediate(val) => Ok(val)
		Position(pos) => Ok(program.get(pos) ? InvalidAddr)
		Relative(offset) => {
			addr = (relative_base + offset).to_u64_try() ? InvalidAddr
			Ok(program.get(addr) ? OOM)
		}
	}
}

WriteParam := [
	Position(U64),
	Relative(I64),
].{
	position : I64 -> Try(WriteParam, _)
	position = |int| Ok(Position(int.to_u64_try() ? InvalidPosition))

	relative : I64 -> WriteParam
	relative = |int| Relative(int)
}

ParamMode := [Position, Immediate, Relative].{
	is_eq : _

	parse : U64 -> Try(ParamMode, _)
	parse = |int| match int {
		0 => Ok(Position)
		1 => Ok(Immediate)
		2 => Ok(Relative)
		other => Err(InvalidParamMode(other))
	}
}

Instruction := [
	Add(Param, Param, WriteParam),
	Multiply(Param, Param, WriteParam),
	Input(WriteParam),
	Output(Param),
	JumpIfTrue(Param, Param),
	JumpIfFalse(Param, Param),
	LessThan(Param, Param, WriteParam),
	Equals(Param, Param, WriteParam),
	AdjustRelativeBase(Param),
	Halt,
].{
	parse : List(I64), U64 -> Try(Instruction, _)
	parse = |program, pc| {
		header : InstructionHeader
		header = {
			instr = program.get(pc) ? InvalidPC
			h = instr.to_u64_try() ? InvalidOpCode
			InstructionHeader.parse(h) ? InvalidHeader
		}

		get_param_mode : U64 -> Try(ParamMode, _)
		get_param_mode = |param_pos| match param_pos {
			0 => Ok(header.modes.0)
			1 => Ok(header.modes.1)
			2 => Ok(header.modes.2)

			other => Err(InvalidHeaderAccess(other))
		}

		parse_param : U64 -> Try(Param, _)
		parse_param = |i| {
			mode = get_param_mode(i)?
			str = program.get(pc + 1 + i)?
			Param.parse(str, mode)
		}

		parse_write_param : U64 -> Try(WriteParam, _)
		parse_write_param = |i| {
			mode = get_param_mode(i)?
			param = program.get(pc + 1 + i) ? InvalidParamOffset

			match mode {
				Immediate => Err(ImmediateModeWriteParam)
				Position => WriteParam.position(param)
				Relative => Ok(WriteParam.relative(param))
			}
		}

		match header.opcode {
			Add => {
				left_param = parse_param(0)?
				right_param = parse_param(1)?
				write_param = parse_write_param(2)?
				Ok(Add(left_param, right_param, write_param))
			}

			Multiply => {
				left_param = parse_param(0)?
				right_param = parse_param(1)?
				write_param = parse_write_param(2)?
				Ok(Multiply(left_param, right_param, write_param))
			}

			Input => {
				write_param = parse_write_param(0)?
				Ok(Input(write_param))
			}

			Output => {
				param = parse_param(0)?
				Ok(Output(param))
			}

			JumpIfTrue => {
				param = parse_param(0)?
				dest = parse_param(1)?
				Ok(JumpIfTrue(param, dest))
			}

			JumpIfFalse => {
				param = parse_param(0)?
				dest = parse_param(1)?
				Ok(JumpIfFalse(param, dest))
			}

			LessThan => {
				left_param = parse_param(0)?
				right_param = parse_param(1)?
				write_param = parse_write_param(2)?
				Ok(LessThan(left_param, right_param, write_param))
			}

			Equals => {
				left_param = parse_param(0)?
				right_param = parse_param(1)?
				write_param = parse_write_param(2)?
				Ok(Equals(left_param, right_param, write_param))
			}

			AdjustRelativeBase => {
				param = parse_param(0)?
				Ok(AdjustRelativeBase(param))
			}

			Halt => Ok(Halt)
		}
	}

	len : Instruction -> U64
	len = |instruction| match instruction {
		Add(_, _, _) => 4
		Multiply(_, _, _) => 4

		Input(_) => 2
		Output(_) => 2

		JumpIfTrue(_, _) => 3
		JumpIfFalse(_, _) => 3

		LessThan(_, _, _) => 4
		Equals(_, _, _) => 4

		AdjustRelativeBase(_) => 2

		Halt => 1
	}
}

Machine := {
	pc : U64,
	program : List(I64),
	input : List(I64),
	output : List(I64),
	relative_base : I64,
	halted : Bool,
}.{
	new : List(I64) -> Machine
	new = |program|
		Machine.(
			{
				pc: 0,
				program: program.concat(List.repeat(0, 256)),
				input: [],
				output: [],
				relative_base: 0,
				halted: False,
			},
		)

	halted : Machine -> Bool
	halted = |Machine.(machine)| machine.halted

	run : Machine -> Try([Done(Machine), Paused(Machine)], _)
	run = |machine| match machine.step() {
		Err(MissingInput(_)) => Ok(Paused(machine))
		Err(err) => Err(err)
		Ok(Done(done_machine)) => Ok(Done(done_machine))
		Ok(Continue(next_machine)) => next_machine.run()
	}

	step : Machine -> Try([Done(Machine), Continue(Machine)], _)
	step = |Machine.({ pc, program, input, output, .. } as machine)| {
		instruction = Instruction.parse(program, pc)?

		continue : _ -> Try([Continue(Machine)], _)
		continue = |properties| {
			new_pc = pc + instruction.len()
			Ok(Continue(Machine.({ ..properties, pc: new_pc })))
		}

		jump_if : Bool, U64 -> Try([Continue(Machine)], _)
		jump_if = |condition, dest| {
			new_pc = if (condition) dest else pc + instruction.len()
			Ok(Continue(Machine.({ ..machine, pc: new_pc })))
		}

		resolve_write : WriteParam -> Try(U64, _)
		resolve_write = |w| {
			match w {
				Position(pos) => Ok(pos)
				Relative(offset) => {
					addr = machine.relative_base + offset
					addr.to_u64_try()
				}
			}
		}

		match instruction {
			Add(l, r, w) => {
				left = l.resolve(machine)?
				right = r.resolve(machine)?
				val = left + right

				write_addr = resolve_write(w)?
				new_program = program.set(write_addr, val)?

				continue({ ..machine, program: new_program })
			}

			Multiply(l, r, w) => {
				left = l.resolve(machine)?
				right = r.resolve(machine)?
				val = left * right

				write_addr = resolve_write(w)?
				new_program = program.set(write_addr, val)?

				continue({ ..machine, program: new_program })
			}

			Input(w) => {
				val = input.get(0) ? MissingInput
				new_input = input.drop_first(1)

				write_addr = resolve_write(w)?
				new_program = program.set(write_addr, val)?

				continue({ ..machine, program: new_program, input: new_input })
			}

			Output(p) => {
				param = p.resolve(machine)?
				new_output = output.append(param)

				continue({ ..machine, output: new_output })
			}

			JumpIfTrue(p, d) => {
				param = p.resolve(machine)?
				dest = d.resolve(machine)?.to_u64_try()?

				jump_if(param != 0, dest)
			}

			JumpIfFalse(p, d) => {
				param = p.resolve(machine)?
				dest = d.resolve(machine)?.to_u64_try()?

				jump_if(param == 0, dest)
			}

			LessThan(l, r, w) => {
				left = l.resolve(machine)?
				right = r.resolve(machine)?
				val = if (left < right) 1 else 0

				write_addr = resolve_write(w)?
				new_program = program.set(write_addr, val)?

				continue({ ..machine, program: new_program })
			}

			Equals(l, r, w) => {
				left = l.resolve(machine)?
				right = r.resolve(machine)?
				val = if (left == right) 1 else 0

				write_addr = resolve_write(w)?
				new_program = program.set(write_addr, val)?

				continue({ ..machine, program: new_program })
			}

			AdjustRelativeBase(p) => {
				param = p.resolve(machine)?
				relative_base = machine.relative_base + param

				continue({ ..machine, relative_base })
			}

			Halt => Ok(Done(Machine.({ ..machine, halted: True })))
		}
	}

	## Give a machine new input, appending to any existing input
	send : Machine, List(I64) -> Machine
	send = |Machine.(machine), new_inputs| {
		input = machine.input.concat(new_inputs)
		Machine.({ ..machine, input })
	}

	## Take all of a machine's output
	drain : Machine -> (Machine, List(I64))
	drain = |Machine.(machine)|
		(
			Machine.({ ..machine, output: [] }),
			machine.output,
		)
}

run_until_done : Machine -> Try(List(I64), _)
run_until_done = |machine| {
	output = match machine.run()? {
		Done(done) => done.drain().1
		Paused(_) => return Err(Paused)
	}

	Ok(output)
}

expect {
	program = parse_input("109,1,204,-1,1001,100,1,100,1008,100,16,101,1006,101,0,99")?
	machine = Machine.new(program)
	output = run_until_done(machine)?

	output == [109, 1, 204, -1, 1001, 100, 1, 100, 1008, 100, 16, 101, 1006, 101, 0, 99]
}

expect {
	program = parse_input("1102,34915192,34915192,7,4,7,99,0")?
	machine = Machine.new(program)
	output = run_until_done(machine)?

	output == [1219070632396864]
}

expect {
	program = parse_input("104,1125899906842624,99")?
	machine = Machine.new(program)
	output = run_until_done(machine)?

	output == [1125899906842624]
}
