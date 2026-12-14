use std::collections::HashMap;

pub fn run(input: String, part: usize) {
    let mut ids: HashMap<String, usize> = HashMap::new();
    for id in input.lines() {
        ids.entry(id.to_string()).and_modify(|e| *e += 1).or_insert(1);
    }
    let mut ids: Vec<(String, usize)> = ids.iter().map(|(id, count)| (id.clone(), *count)).collect();
    if part == 1 {
        ids.sort_by_key(|a| std::cmp::Reverse(a.1));
    } else {
        ids.sort_by_key(|a| a.1);
    }
    let res = ids.iter().take(3).fold(1, |acc, (id, _)| acc * id.parse::<usize>().expect("Failed to parse ID as usize"));

    println!("{res}");
}