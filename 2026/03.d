import std;
import std.stdio;

// TASK 1

// returns positions of '#' symbols in given line
int[] get_bangs(ref const string line) {
    int[] bangs;
    foreach(i, char c; line) {
        if(c == '#') {
            bangs ~= cast(int) i;
        }
    }
    return bangs;
}

alias Pair = Tuple!(int, "x", int, "y");

Generator!Pair get_pairs_horizontal(int[] bangs) {
  return new Generator!Pair({
      foreach (i, int x; bangs) {
      foreach (int y; bangs[1+i..$]) {
      yield(Pair(x,y));
      }
      }
      });
}

bool has_square(string[] input, ulong line_i, const ref Pair pair) {
  int width = pair.y - pair.x;
  if(input.length <= line_i + width) 
    return false;

  auto bottom = input[line_i + width];
  assert(bottom.length >= pair[1], format("bottom is too short! %s pair right is %d  ", bottom, pair[1]));
  return bottom[pair[0]] == '#' && bottom[pair[1]] == '#';
}

int solve1(string[] input){
  int squares = 0;
  foreach(i, ref const string s; input) {
    int[] bangs = get_bangs(s);
    foreach(pair; get_pairs_horizontal(bangs)) {
      squares += has_square(input, i, pair);
    }
  }

  return squares;
}

// TASK 2 

// binary search is faster to run but slower to write code for
int find_min_ge(int[] xs, int x) {
  foreach(i, y; xs) {
    if(y>x)
      return cast(int)(i);
  }
  return -1;
}

Generator!(Tuple!(int,int)) get_pairs_angled(int[] line, int[] other_line) {
  return new Generator!(Tuple!(int,int))({
      foreach (int x; line) {
      int start = find_min_ge(other_line, x);
      if(start < 0) {continue;}
      foreach (int y; other_line[start..$]) {
      yield(tuple(x,y));
      }
      }
      });
}

bool has_square(const string[] input, Pair a, Pair b) {
  int dx = b.y - a.y;
  int dy = b.x - a.x;
  if(a.x + dx >= input.length || a.y - dy < 0
      || b.x + dx >= input.length || b.y - dy < 0
    )
    return false;

  assert(dx >= 0);
  assert(dy >= 0);

  return input[a.x + dx][a.y - dy] == '#'
      && input[b.x + dx][b.y - dy] == '#';
}

int[][T] get_bangs(int T)(ref const string[T] input) {
  int[][T] bangs;
  foreach(i, line; input) bangs[i] = get_bangs(line);
  return bangs;
}

int solve2(int T)(ref const string[T] input) {
  int squares = 0;
  auto bangs = get_bangs(input);
  foreach(i, ref line; bangs) {
    foreach(j, ref other_line; bangs[i..$]) {
      foreach(pair; get_pairs_angled(line, other_line)) {
        squares += has_square(input, Pair(cast(int)i, pair[0]), Pair(cast(int)(i+j), pair[1]));
      }
    }
  }
  return squares;
}

void main(string[ ] args) {
  string[141] input;
  foreach(int i, string line; lines(File("03.in.txt", "r"))) {
    if(i > 0 && line.length != input[0].length) break;
    writeln("reading line " ~ to!string(i) ~ " of length ", line.length);
    input[i] = line;
  }
  writeln("Read ", input.length, " lines");

  writeln(solve1(input));
  writeln(solve2(input));
}
