import { Deferred } from '@inertiajs/react';

interface Result {
    part1: string;
    part2: string;
    error: string;
}

// Each answer is a deferred prop, named like day01Test or day01Input.
type Props = { days: number[] } & Record<string, Result | undefined>;

function propKey(day: number, kind: 'Test' | 'Input') {
    return `day${String(day).padStart(2, '0')}${kind}`;
}

export default function Index(props: Props) {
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
                    {props.days.map((day) => (
                        <tr key={day} className="border-b border-zinc-100">
                            <td className="py-2 pr-4">{day}</td>
                            <Answers name={propKey(day, 'Test')} result={props[propKey(day, 'Test')]} />
                            <Answers name={propKey(day, 'Input')} result={props[propKey(day, 'Input')]} />
                        </tr>
                    ))}
                </tbody>
            </table>
        </main>
    );
}

function Answers({ name, result }: { name: string; result?: Result }) {
    return (
        <Deferred
            data={name}
            fallback={
                <td colSpan={2} className="py-2 pr-4 text-zinc-400">
                    solving…
                </td>
            }
        >
            {result?.error ? (
                <td colSpan={2} className="py-2 pr-4 text-red-600">
                    {result.error}
                </td>
            ) : (
                <>
                    <td className="py-2 pr-4">{result?.part1}</td>
                    <td className="py-2 pr-4">{result?.part2}</td>
                </>
            )}
        </Deferred>
    );
}
