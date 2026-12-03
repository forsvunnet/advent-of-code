interface Result {
    part1: string;
    part2: string;
    error: string;
}

interface Row {
    day: number;
    test: Result;
    input: Result;
}

export default function Index({ rows }: { rows: Row[] }) {
    return (
        <main className="mx-auto max-w-3xl px-4 py-12 text-zinc-800">
            <h1 className="mb-6 text-2xl font-semibold">Advent of Code 2026</h1>

            <table className="w-full text-left text-sm">
                <thead className="border-b border-zinc-300 text-zinc-500">
                    <tr>
                        <th className="py-2 pr-4">Day</th>
                        <th className="py-2 pr-4">Test part 1</th>
                        <th className="py-2 pr-4">Test part 2</th>
                        <th className="py-2 pr-4">Part 1</th>
                        <th className="py-2">Part 2</th>
                    </tr>
                </thead>
                <tbody className="font-mono">
                    {rows.map((row) => (
                        <tr key={row.day} className="border-b border-zinc-100">
                            <td className="py-2 pr-4">{row.day}</td>
                            <Answers result={row.test} />
                            <Answers result={row.input} />
                        </tr>
                    ))}
                </tbody>
            </table>
        </main>
    );
}

function Answers({ result }: { result: Result }) {
    if (result.error) {
        return (
            <td colSpan={2} className="py-2 pr-4 text-red-600">
                {result.error}
            </td>
        );
    }

    return (
        <>
            <td className="py-2 pr-4">{result.part1}</td>
            <td className="py-2 pr-4">{result.part2}</td>
        </>
    );
}
