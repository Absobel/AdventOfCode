mod day1;
mod day2;

pub fn run(day: &str, part: &str, is_test: bool) {
    let input_name = if is_test { "test.txt" } else { "input.txt" };
    let input_path = format!("src/input/{day}/{input_name}");
    let input = std::fs::read_to_string(input_path).expect("Failed to read input file");

    let part = part.parse::<usize>().expect("Failed to parse part as usize");
    if part != 1 && part != 2 {
        println!("Invalid part. Must be 1 or 2.");
        return;
    }

    match day {
        "1" => day1::run(input, part),
        "2" => day2::run(input, part),
        _ => {
            println!("Invalid day or part.");
        }
    }
}