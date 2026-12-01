#include <stdio.h>
#include <stdlib.h>

int imax(int *arr, size_t size, int ignore_1, int ignore_2){
	int max = 0;
	int imax = 0;
	for (int i = 0; i < size; i ++) {
		if (arr[i] > max && i != ignore_1 && i != ignore_2){
			imax = i;
			max = arr[i];
		}
	}
	return imax;
}

int imin(int *arr, size_t size, int max, int ignore_1, int ignore_2){
	int min = max;
	int imin = 0;
	for (int i = 0; i < size; i ++) {
		if (arr[i] > 0 && arr[i] < min && i != ignore_1 && i != ignore_2){
			imin = i;
			min = arr[i];
		}
	}
	return imin;
}

int main() {
	FILE* fptr = fopen("input", "r");

	// Find max
	int max = 0;
	char line[256];
	while (fgets(line, sizeof(line), fptr) != NULL) {
        int current = atoi(line);
		if (current > max) max = current;
    }

	fseek(fptr, 0, SEEK_SET);
	int *eff = calloc(max+1, sizeof(*eff));

	while (fgets(line, sizeof(line), fptr) != NULL) {
        int current = atoi(line);
		eff[current]++;
    }

	int first = imax(eff, max+1, 0, 0);
	int second = imax(eff, max+1, first, 0);
	int third = imax(eff, max+1, first, second);

	printf("Part 1: %d\n", first * second * third);

	first = imin(eff, max+1, third, 0, 0);
	second = imin(eff, max+1, third, first, 0);
	third = imin(eff, max+1, third, first, second);

	printf("Part 2: %d\n", first * second * third);

	return 0;
}
