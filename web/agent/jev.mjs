// A short policy can replace the original goal. The program, bindings,
// library replies and continuation stay at the desk.
export async function askJev({ context, question, options }, signal) {
  const criteria = Object.fromEntries(options.map((text, i) => [`option${i}`, text]));
  const response = await fetch("https://api.typesafe.ai/v1/systemone", {
    method: "POST", signal: AbortSignal.any([signal, AbortSignal.timeout(10000)]),
    headers: { "Content-Type": "application/json", Authorization: `Bearer ${process.env.TYPESAFE_API_KEY}` },
    body: JSON.stringify({ model: "jev-latest", state: { user_need: context }, questions: {
      pick: { type: "choice", criteria,
        instructions: { question, task: "Select the option that best fits `user_need`." } },
      supported: { type: "noul",
        instructions: { question, options, task: "Does `user_need` favor one of these options over the others?" },
        criteria: { true: "The situation or preference points to a particular option, even implicitly.",
          false: "No preference, equally good fits, or none apply." } },
    } }),
  });
  if (!response.ok) throw Error(`TypeSafe HTTP ${response.status}`);
  return response.json();
}

export function judgment({ model, answers: { pick, supported } }, options) {
  const ids = options.map((_, i) => `option${i}`);
  const index = ids.indexOf(pick.choice);
  const probabilities = ids.map(id => pick.probabilities[id]);
  const support = supported.noul;
  if (typeof model !== "string" || pick.type !== "choice" || supported.type !== "noul" || index < 0 ||
      Object.keys(pick.probabilities).length !== ids.length ||
      ![...probabilities, support].every(p => Number.isFinite(p) && p >= 0 && p <= 1) ||
      Math.abs(probabilities.reduce((a, b) => a + b) - 1) > 0.01 || probabilities[index] !== Math.max(...probabilities))
    throw Error("Invalid Jev answer");
  return { model, probabilities, support, index, accepted: support >= 0.8 && probabilities[index] >= 0.9 };
}
