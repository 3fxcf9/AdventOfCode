#include <stdlib.h>
#include <stdio.h>

// roygbv
enum Instruction {RED, ORANGE, YELLOW, GREEN, BLUE, VIOLET};

enum Instruction parse_char (char c) {
	switch (c) {
	case 'r':
		return RED;
	case 'o':
		return ORANGE;
	case 'y':
		return YELLOW;
	case 'g':
		return GREEN;
	case 'b':
		return BLUE;
	case 'v':
		return VIOLET;
	default:
		fprintf(stderr, "Error: incorrect instruction");
		exit(-1);
	}
}

int distance(int position, int instruction) {
	if (instruction > position) return instruction - position;
	return instruction - position + 6;
}

int execute_best_instruction(int* position, int* remaining) {
	int best_instruction = -1;
	int initial_position = *position;
	for (int i = 0; i < 6; i++) {
		int dist = distance(initial_position % 6, i);
		if (initial_position + dist > *position && remaining[i] > 0) {
			*position = initial_position + dist;
			best_instruction = i;
		}
	}
	return best_instruction;
}

int main() {
	FILE* fptr = fopen("input", "r");

	char c;
	int position = 0;
	int remaining[6] = {0,0,0,0,0,0};
	while ((c = fgetc(fptr)) != EOF) {
		if (c == '\n') break;
		enum Instruction i = parse_char(c);
		remaining[i]++;
		position += distance(position % 6, i);
	}

	printf("Part 1: %d\n", position);

	// Part 2

	position = 0;
	int best_move;
	while ((best_move = execute_best_instruction(&position, remaining)) > -1) {
		// position += 6 * (remaining[best_move] - 1);
		// remaining[best_move] = 0;
		remaining[best_move]--;
	}
	printf("Part 2: %d\n", position);
}

