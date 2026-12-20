% Calculate Pi using the Leibniz formula (vectorised)

rounds = csvread('rounds.txt');

% Signed denominators -(2n-1) or -(2n-3), ..., -3, 1, 5, ...: n terms, step 4.
% Reuse one small offset vector so each chunk allocates little memory.
% Octave computes x .^ -1 as 1 / x in a tighter loop than 1 ./ x.
chunk = 65536;
offsets = 4 * (0:(chunk - 1));
first = 1 + mod(rounds, 2) * 2 - 2 * rounds;

total = 0;
for done = 0:chunk:(rounds - 1)
    sz = min(chunk, rounds - done);
    base = first + 4 * done;
    if sz == chunk
        total = total + sum((offsets + base) .^ -1);
    else
        total = total + sum((offsets(1:sz) + base) .^ -1);
    end
end
pi = 4 * total;

fprintf('%0.16f\n', pi)
