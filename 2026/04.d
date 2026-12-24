import std;
import std.stdio;

/**
 * Given: word `w` of letters and question marks '?'
 * Return: length of shortest word u such that `w` is a prefix of the infinite repetition of `u`.
 */
ulong solveWord(const string str) @safe {
  char[][] attempts;
  attempts.reserve(str.length);

  foreach(n, char c; str) {
    attempts ~= str[0..n + 1].dup;
    foreach(ref char[] attempt; attempts) {
      // we've read 'n' letters, and after repeating this attempt until now we
      if(!attempt.length) continue;
      ulong i = n % attempt.length;
      if(attempt[i] == '?') attempt[i] = c;
      if(attempt[i] != c && c != '?') attempt = [];
    }
  }

  foreach(attempt; attempts)
    if(attempt.length)
      return attempt.length;

  assert(false, "Logical error - no attempt found.");
}

void main1() {
  int ops = 0;
  foreach(const ref string str; lines(stdin)) {
    ops += solveWord(str[0..$-1]);
  }
  writeln(ops);
}

void main2() {
  string str; 
  foreach(string line; lines(stdin)) {
    str ~= line[0..$-1]; // cut off trailing newline
  }

  writeln(solveWord(str));
}

void main () { main2(); }
