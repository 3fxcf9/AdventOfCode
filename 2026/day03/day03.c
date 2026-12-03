#include <stdlib.h>
#include <stdio.h>

int max(int a, int b) { return a > b ? a : b; }

enum MapItem: char {NOTHING, TREE};

int main() {
	FILE *fptr = fopen("input", "r");

	char line[256];
	int line_count = 0;
	while (fgets(line, sizeof(line), fptr) != NULL) {
		line_count++;
	}

	int line_length = 0;
	while (line[line_length] != '\0' &&
		line[line_length] != '\n') {
		line_length++;
	}

	if (line_count != line_length){
		exit(EXIT_FAILURE);
		fprintf(stderr, "Error: incorrect input");
	}

	int n = line_count;

	enum MapItem (*map)[n] = calloc(n, sizeof *map);

	fseek(fptr, 0, SEEK_SET);
	int col;
	char c;
	for (int row = 0; fgets(line, sizeof(line), fptr) != NULL; row++) {
		for (col = 0; (c = line[col]) != '\n'; col++) {
			if (c == '#') map[row][col] = TREE;
		}
	}
	fclose(fptr);

	int count = 0;
	int width;
	for (int row = 0; row < n; row++) {
		for (col = 0; col < n; col++) {
			if (map[row][col] == NOTHING) continue;
			int max_width = n - max(row, col);
			for (width = 1; width < max_width; width++) {
				if (map[row+width][col] == TREE && map[row][col+width] == TREE && map[row+width][col+width] == TREE)
					count++;
			}
		}
	}

	printf("Part 1: %d\n", count);

	count = 0;
	int dr,dc,dc_max;
	for (int row = 0; row < n; row++) {
		for (col = 0; col < n; col++) {
			if (map[row][col] == NOTHING) continue;
			// 1 2
			// 4 3
			// To fit a dr,dc rotated square (dr (resp. dc) is the vertical (resp. horizontal) distance between the two first points of the square, numbered as above), dr and dc must satisfy (cf. attached image)
			// dr = 0 .. c
			// dc = 1 .. n - max(r+dr,c) - 1

			for (dr = 0; dr <= col; dr++) {
				dc_max = n - max(row+dr, col) - 1;
				if (dc_max <= 0) break;
				for (dc = 1; dc <= dc_max; dc++) {

					if (map[row+dr][col+dc] == TREE
					 && map[row+dr+dc][col+dc-dr] == TREE
					 && map[row+dc][col-dr] == TREE)
						count++;

				}
			}
		}
	}

	printf("Part 2: %d\n", count);

	free(map);

	return 0;
}









