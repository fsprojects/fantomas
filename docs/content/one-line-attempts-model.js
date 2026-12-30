// A small copy of what Context.fs does for a one-line attempt, for one-line-attempts.js to play.
// It follows `WriterModel.update` and `shortExpressionWithFallback`, and leaves out trivia, `Dummy`
// and `WriteBeforeNewline`. Every step is recorded as a frame, so the player can go back and forth.
//
// Nothing here draws anything, so it can run outside a browser, to compare it with Fantomas itself.

const INDENT_SIZE = 4;

/** Runs `print` on an empty context, and returns a frame for every step. */
export function record(example, pageWidth) {
    let nextId = 0;
    let events = [];
    let model = {column: 0, indent: 0, line: 0, mode: {name: "Standard"}};
    // The printers at work, the outermost first. Fantomas has no such list: every attempt is a call,
    // which holds on to the mode it found.
    let stack = [];
    // The piece of the printer that runs while no attempt is going on. An attempt has an `at` and `within` of its own.
    let outside = {};
    const frames = [];

    const frame = (kind, note, extra) => frames.push({
        kind, note, model, pageWidth,
        // The mode only says so at the next event, when the line is already too long.
        over: model.mode.name === "ConfirmedMultiline" || note.id === "alsoOver",
        events: [...events],
        stack: stack.map(entry => ({...entry})),
        outside,
        ...extra
    });

    const isOver = () => model.mode.name === "ConfirmedMultiline";
    const isTooLong = lastColumn => model.column > Math.min(lastColumn, pageWidth);
    const updateTop = change => stack = stack.with(-1, {...stack.at(-1), ...change});

    // `writerEvent`: the event always goes in the list, and the model decides whether it still counts.
    function append(event) {
        events = [...events, {...event, id: nextId++}];
        const attempt = model.mode.name === "ShortExpression";

        if (attempt && (event.type === "WriteLine" || isTooLong(model.mode.lastColumn))) {
            const limit = Math.min(model.mode.lastColumn, pageWidth);
            const column = model.column;
            model = {...model, mode: {name: "ConfirmedMultiline"}};
            frame("over", event.type === "WriteLine" ? {id: "newline"} : {id: "tooLong", column, limit});
            return;
        }

        switch (event.type) {
            case "Write": model = {...model, column: model.column + event.text.length}; break;
            case "WriteLine": model = {...model, line: model.line + 1, column: model.indent}; break;
            case "IndentBy": model = {...model, indent: model.indent + INDENT_SIZE}; break;
            case "UnIndentBy": model = {...model, indent: model.indent - INDENT_SIZE}; break;
        }
        // What is written outside every attempt gets a word of explanation: it is not part of the choice.
        if (stack.length === 0 && event.text?.trim()) frame("decision", {id: "outside", text: event.text});
        else frame("write", {id: event.type, text: event.text});
    }

    // `+>`: once an attempt is over, the rest is not printed.
    const seq = (...steps) => () => {
        for (const step of steps) {
            if (isOver()) return;
            step();
        }
    };

    // `shortExpressionWithFallback`
    const attempt = ({printer, node, setting, short, long}) => () => {
        const outer = model.mode;
        const startColumn = model.column;
        // `expressionFitsOnRestOfLine` goes up to the page width, `isShortExpression` a number of columns from here.
        const width = example.settings[setting];
        const lastColumn = setting === undefined ? pageWidth : startColumn + width;
        const nested = outer.name === "ShortExpression";
        // The attempt that set the mode there is now.
        const around = nested ? {printer: stack.findLast(s => s.state === "short").printer, lastColumn: outer.lastColumn} : null;

        if (outer.name === "ConfirmedMultiline" || nested && isTooLong(outer.lastColumn)) return;

        const entry = {printer, node, startColumn, lastColumn, setting, width};
        const lineSoFar = layout(events).filter(e => e.type === "Write" && e.line === model.line).map(e => e.text).join("");

        if (nested && lastColumn >= outer.lastColumn) {
            stack = [...stack, {...entry, state: "shortcut"}];
            frame("decision", {id: "shortcut", ...entry, around});
            short();
            stack = stack.slice(0, -1);
            return;
        }

        const backup = events.length;
        const before = model;
        stack = [...stack, {...entry, state: "short", backup}];
        model = {...model, mode: {name: "ShortExpression", lastColumn}};
        frame("decision", {id: "start", ...entry, lineSoFar, around, pageWidth});
        short();

        if (isOver() || isTooLong(lastColumn)) {
            const limit = Math.min(lastColumn, pageWidth);
            updateTop({state: "failed"});
            frame("decision", {id: "failed", printer, column: model.column, limit, over: isOver()});

            if (nested && isTooLong(outer.lastColumn)) {
                model = {...model, mode: outer};
                stack = stack.slice(0, -1);
                frame("decision", {id: "alsoOver", printer, column: model.column, limit: Math.min(outer.lastColumn, pageWidth), around});
                return;
            }

            const removed = events.length - backup;
            events = events.slice(0, backup);
            model = before;
            updateTop({state: "long", at: undefined, within: undefined});
            frame("decision", {id: "rollback", printer, removed, column: model.column, mode: model.mode});
            long();
        } else {
            model = {...model, mode: outer};
            updateTop({state: "fits"});
            frame("decision", {id: "fits", printer, column: model.column, limit: Math.min(lastColumn, pageWidth), mode: model.mode});
        }
        stack = stack.slice(0, -1);
    };

    // Which piece of the line in the printer runs: the pieces are marked in one-line-attempts.js, and counted from 0.
    const mark = (change, steps) => () => {
        if (stack.length === 0) outside = {...outside, ...change};
        else updateTop(change);
        seq(...steps)();
    };
    const at = (piece, ...steps) => mark({at: piece, within: undefined}, steps);
    // The piece can be a name, such as `lhs`. This is the piece that runs on the line that says what the name stands for.
    const within = (line, piece, ...steps) => mark({within: {line, piece}}, steps);

    const write = text => () => append({type: "Write", text});
    const newline = () => append({type: "WriteLine"});
    const indent = () => append({type: "IndentBy"});
    const unindent = () => append({type: "UnIndentBy"});
    const space = write(" ");

    frame("decision", {id: "ready"});
    example.print({attempt, seq, at, within, write, newline, indent, unindent, space})();
    frame("decision", {id: "done", count: events.length});
    return frames;
}

/** `dump`: walks the events once and builds the text. */
export function layout(events) {
    const placed = [];
    let line = 0, column = 0, indent = 0;
    for (const event of events) {
        placed.push({...event, line, column});
        switch (event.type) {
            case "Write": column += event.text.length; break;
            case "WriteLine": line++; column = indent; break;
            case "IndentBy": indent += INDENT_SIZE; break;
            case "UnIndentBy": indent -= INDENT_SIZE; break;
        }
    }
    return placed;
}

export function dump(events) {
    const lines = [];
    for (const {type, text, line, column} of layout(events)) {
        if (type === "Write") lines[line] = (lines[line] ?? "").padEnd(column) + text;
    }
    return lines.map(line => line.trimEnd()).join("\n");
}

// The three printers of the first example, as `genBinding` and `genExpr` in CodePrinter.fs have them.
const binding = ({attempt, seq, at, within, write, newline, indent, unindent, space}, name, body) => {
    const keyword = at(0, within("keyword", 0, write("let")), within("keyword", 1, space));
    const lhs = at(0, within("lhs", 0, write(name)), within("lhs", 1, space), within("lhs", 2, write("=")));
    return seq(keyword, attempt({
        printer: "binding", node: name, setting: "fsharp_max_value_binding_width",
        short: seq(lhs, at(1, space), at(2, body)),
        long: seq(lhs, at(1, indent, newline), at(2, body), at(1, unindent))
    }));
};

const call = ({attempt, seq, at, within, write, newline, indent, unindent, space}, name, args) => {
    const fn = at(0, within("name", 0, write(name)));
    const argsWith = sep => at(2, ...args.map((arg, i) => seq(
        ...(i === 0 ? [] : [within("args", 0, sep)]), within("args", 1, arg)
    )));
    return attempt({
        printer: "call", node: name,
        short: seq(fn, at(1, space), argsWith(space)),
        long: seq(fn, at(1, indent, newline), argsWith(newline), at(1, unindent))
    });
};

const infix = ({attempt, seq, at, within, write, newline, space}, left, right) => {
    const lhs = at(0, within("lhs", 0, write(left)));
    const op = at(2, within("op", 0, write("+")));
    const rhs = at(4, within("rhs", 0, write(right)));
    return seq(
        write("("),
        attempt({
            printer: "infix", node: `${left} + ${right}`, setting: "fsharp_max_infix_operator_expression",
            short: seq(lhs, at(1, space), op, at(3, space), rhs),
            long: seq(lhs, at(1, newline), op, at(3, space), rhs)
        }),
        write(")")
    );
};

// The value of a field makes a one-line attempt of its own as well, which changes nothing here and is left out.
const recordOfOneField = ({attempt, seq, at, within, write, space}, field, value) => {
    // Cramped brackets put every field on a line of its own, and there is only one.
    const fields = () => seq(
        at(0, write("{"), space),
        at(1, within("fields", 0, write(field), space, write("="), space, write(value))),
        at(2, space, write("}"))
    );
    return attempt({
        printer: "record", node: field, setting: "fsharp_max_record_width",
        short: fields(), long: fields()
    });
};

// `source` is the input, cut up in the nodes that make an attempt: `node` tells which attempt that is.
export const examples = {
    nested: {
        title: "A call that does not fit",
        source: ["let ", {node: "total", printer: "binding", parts: ["total = ", {
            node: "compute", printer: "call", parts: [
                "compute (", {node: "first + second", printer: "infix", parts: ["first + second"]},
                ") (", {node: "third + fourth", printer: "infix", parts: ["third + fourth"]}, ")"
            ]
        }]}],
        settings: {fsharp_max_value_binding_width: 80, fsharp_max_infix_operator_expression: 80},
        pageWidth: 40,
        widths: {min: 24, max: 60},
        printers: ["binding", "call", "infix"],
        print: p => binding(p, "total", call(p, "compute", [infix(p, "first", "second"), infix(p, "third", "fourth")]))
    },
    stricter: {
        title: "A record that is too wide",
        source: ["let ", {node: "user", printer: "binding", parts: ["user = ", {
            node: "create", printer: "call", parts: ["create ", {
                node: "Name", printer: "record", parts: ['{ Name = "a rather long name for someone" }']
            }]
        }]}],
        settings: {
            fsharp_max_value_binding_width: 80, fsharp_max_record_width: 40, fsharp_multiline_bracket_style: "cramped"
        },
        pageWidth: 120,
        printers: ["binding", "call", "record"],
        print: p => binding(p, "user", call(p, "create", [recordOfOneField(p, "Name", '"a rather long name for someone"')]))
    }
};
