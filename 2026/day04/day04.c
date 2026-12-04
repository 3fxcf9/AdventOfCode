#include <stdio.h>
#include <stdlib.h>
#include <string.h>

char satisfied_mod(char* line, int mod) {
	char *eff = calloc(mod, sizeof *eff);
	char c;
	for (int col = 0; (c = line[col]) != '\n'; col++) {
		if (c == '?') continue;
		if (eff[col % mod] != 0 && eff[col % mod] != c) {
			free(eff);
			return 0;
		}
		eff[col % mod] = c;
	}

	free(eff);
	return 1;
}

int main() {
	FILE *fptr = fopen("input", "r");
	size_t file_lenght = 0;
	int mod;

	char line[256];
	int solution = 0;
	while (fgets(line, sizeof(line), fptr) != NULL) {
		int line_length = strlen(line)-1;
		file_lenght += line_length;
		for (mod = 1; mod < line_length; mod ++)
			if (satisfied_mod(line, mod))
				break;
		solution += mod;
	}

	printf("Part 1: %d\n",solution);

	char single_barcode[file_lenght+1];
	fseek(fptr, 0, SEEK_SET);
	int c;
	int i = 0;
	while ((c = fgetc(fptr)) != EOF)
    {
        if (c != '\n') single_barcode[i++] = c;
    }
	single_barcode[i] = '\n';

	for (mod = 1; mod < i; mod ++)
		if (satisfied_mod(single_barcode, mod))
			break;

	printf("Part 2: %d\n", mod);

	fclose(fptr);
}
