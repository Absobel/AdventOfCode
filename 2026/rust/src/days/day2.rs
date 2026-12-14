use std::collections::HashMap;

pub fn run(input: String, part: usize) {
    if part == 1 {
        part1(input);
    } else {
        part2(input);
    }
}

fn letter_to_nb(letter: char) -> usize {
    match letter {
        'r' => 1,
        'o' => 2,
        'y' => 3,
        'g' => 4,
        'b' => 5,
        'v' => 6,
        _ => unreachable!(),
    }
}

fn part1(input: String) {
    let mut current = 1;
    let mut res = 0;
    for letter in input.chars() {
        let next = letter_to_nb(letter);
        if next > current {
            res += next - current;
        } else {
            res += 6 + next - current;
        }
        current = next;
    }
    println!("{res}");
}

fn part2(input: String) {
    let mut path: HashMap<char, usize> = HashMap::new();
    for letter in input.chars() {
        path.entry(letter).and_modify(|e| *e += 1).or_insert(1);
    }
    let letters = ['r', 'v', 'b', 'g', 'y', 'o'];
    let mut res = 0;
    let mut current = 1;
    for letter in letters {
        let repeat = path.get(&letter).unwrap_or(&0);
        for _ in 0..*repeat {
            let next = letter_to_nb(letter);
            if next > current {
                res += next - current;
            } else {
                res += 6 + next - current;
            }
            current = next;
        }
    }

    println!("{res}");
}
