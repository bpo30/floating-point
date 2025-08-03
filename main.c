#include "return_codes.h"

#include <stdint.h>
#include <stdio.h>

#define NORMAL 0
#define ZERO 1
#define INFINITY 2
#define NAN 3

typedef struct float_point_number
{
	uint8_t sign;
	uint8_t special_cases;
	int16_t exponent;
	uint32_t rounding_inf;
	uint64_t mantissa;
	char format;
} float_point_number;

int overflow_check(float_point_number *number)
{
#define MAX_LIMIT_EXPONENT ((number->format == 'f') ? 127 : 15)
#define MIN_LIMIT_EXPONENT ((number->format == 'f') ? -148 : -25)

	if (number->special_cases == NORMAL)
	{
		if (number->exponent > MAX_LIMIT_EXPONENT)
		{
			number->special_cases = (number->mantissa == 0) ? INFINITY : NAN;
			number->exponent = UINT16_MAX;
			number->mantissa = (number->mantissa == 0) ? 0 : number->mantissa;
		}
		else if (number->exponent < MIN_LIMIT_EXPONENT && number->mantissa == 0)
		{
			number->special_cases = ZERO;
			number->exponent = 0;
		}

		if (number->mantissa == 0)
		{
			number->special_cases = (number->exponent == 0) ? ZERO : INFINITY;
		}
	}

	return SUCCESS;
}

int normalize(float_point_number *number)
{
#define MAX_BITS_AMOUNT ((number->format == 'f') ? 24 : 11)
	uint64_t temp = number->mantissa;
	uint8_t i = 0;

	if (number->special_cases != NORMAL)
	{
		goto end_of_normalize;
	}

	while (temp != 0)
	{
		i++;
		temp >>= 1;
	}
	if (i > MAX_BITS_AMOUNT)
	{
		for (uint8_t j = 0; j < (i - MAX_BITS_AMOUNT); j++)
		{
			number->rounding_inf *= 2;
			number->rounding_inf += number->mantissa % 2;
			number->mantissa >>= 1;
			number->exponent++;
		}
	}
	else
	{
		if (number->mantissa << number->exponent < 1 << (MAX_BITS_AMOUNT - 3))
		{
			while (number->mantissa >> (MAX_BITS_AMOUNT - 1) < 1 && number->mantissa != 0)
			{
				number->mantissa <<= 1;
				number->exponent--;
			}
		}
		else
		{
			number->mantissa <<= (MAX_BITS_AMOUNT - i);
			number->exponent += (MAX_BITS_AMOUNT - i);
		}
	}

end_of_normalize:
	return SUCCESS;
}

void round_toward_zero(float_point_number *number)
{
	if (number->special_cases == NORMAL)
	{
		normalize(number);
	}
}

void round_toward_nearest_even(float_point_number *number)
{
	if (number->special_cases == NORMAL)
	{
		number->mantissa += (number->rounding_inf == 1) ? number->mantissa % 2 : number->rounding_inf % 2;
	}
}

int check_special_roundings(float_point_number *number, uint8_t sign_check)
{
#define MAX_EXP ((number->format == 'f') ? 127 : 15)
#define MAX_MAN ((number->format == 'f') ? 0xFFFFFF : 0x7FF)
	if (number->special_cases == INFINITY && number->sign == sign_check)
	{
		number->special_cases = NORMAL;
		number->mantissa = MAX_MAN;
		number->exponent = MAX_EXP;
		return 1;
	}
	return 0;
}

void round_toward_inf(float_point_number *number, int toward_pos_inf)
{
	if (number->special_cases == NORMAL && number->rounding_inf != 0)
	{
		number->mantissa += (number->sign == !toward_pos_inf);
	}
	else
	{
		check_special_roundings(number, toward_pos_inf);
	}
}

void round_toward_pos_inf(float_point_number *number)
{
	round_toward_inf(number, 1);
}

void round_toward_neg_inf(float_point_number *number)
{
	round_toward_inf(number, 0);
}

void align_exponents(float_point_number *a, float_point_number *b)
{
	float_point_number *min = (a->exponent < b->exponent) ? a : b;
	float_point_number *max = (a->exponent < b->exponent) ? b : a;

	if (max->exponent - min->exponent < 39)
	{
		while (min->exponent != max->exponent)
		{
			max->mantissa <<= 1;
			max->exponent--;
		}
	}
	else
	{
		while (min->exponent != max->exponent)
		{
			min->rounding_inf += min->mantissa % 2;
			min->rounding_inf <<= 1;
			min->mantissa >>= 1;
			min->exponent++;
		}
	}
	max->rounding_inf = min->rounding_inf;
}

int check_special_add_sub(float_point_number *result, float_point_number *a, float_point_number *b)
{
	if ((a->special_cases == INFINITY && b->special_cases == INFINITY && a->sign != b->sign) ||
		(a->special_cases == NAN || b->special_cases == NAN))
	{
		result->special_cases = NAN;
		result->sign = b->sign;
	}
	else if (a->special_cases == INFINITY || b->special_cases == INFINITY)
	{
		result->special_cases = INFINITY;
		result->sign = (a->special_cases == INFINITY) ? a->sign : b->sign;
	}
	else
	{
		if (a->special_cases != ZERO && b->special_cases != ZERO)
		{
			align_exponents(a, b);
			result->exponent = a->exponent;
		}
		else
		{
			result->exponent = a->exponent + b->exponent;
		}
		return 0;
	}

	return 1;
}

void add(float_point_number *result, float_point_number *a, float_point_number *b)
{
	if (check_special_add_sub(result, a, b))
	{
		goto end_of_addition;
	}

	if (a->sign ^ b->sign)
	{
		const float_point_number *max = (a->sign < b->sign) ? a : b;
		const float_point_number *min = (a->sign > b->sign) ? a : b;
		result->mantissa = (min->mantissa < max->mantissa) ? max->mantissa - min->mantissa : min->mantissa - max->mantissa;
		result->sign = (min->mantissa < max->mantissa) ? max->sign : min->sign;
		result->special_cases = (result->mantissa == 0) ? ZERO : NORMAL;
	}
	else
	{
		result->mantissa = a->mantissa + b->mantissa;
		result->sign = a->sign;
	}

end_of_addition:
	result->format = a->format;
}

void subtract(float_point_number *result, float_point_number *a, float_point_number *b)
{
	b->sign = !b->sign;
	add(result, a, b);
}

void multiply(float_point_number *result, const float_point_number *a, const float_point_number *b)
{
#define MAN_BITS_AMOUNT ((a->format == 'f') ? 23 : 10)

	if (a->special_cases == NAN || b->special_cases == NAN)
	{
		result->special_cases = NAN;
	}
	else if (a->special_cases == INFINITY || b->special_cases == INFINITY)
	{
		if (b->special_cases == ZERO || a->special_cases == ZERO)
		{
			result->special_cases = NAN;
		}
		else
		{
			result->special_cases = INFINITY;
		}
	}
	else if (a->special_cases == ZERO || b->special_cases == ZERO)
	{
		result->special_cases = ZERO;
	}
	else
	{
		result->exponent = a->exponent + b->exponent - MAN_BITS_AMOUNT;
		result->mantissa = a->mantissa * b->mantissa;
		result->format = a->format;
		result->special_cases = NORMAL;
	}

	result->sign = a->sign ^ b->sign;
}

void divide(float_point_number *result, const float_point_number *a, const float_point_number *b)
{
#define MAN_BITS_AMOUNT ((a->format == 'f') ? 23 : 10)
#define MAN_BUFFER_OFFSET 40

	if (b->special_cases == INFINITY && a->special_cases == INFINITY || (a->special_cases == NAN || b->special_cases == NAN))
	{
		result->special_cases = NAN;
		result->sign = 0;
		fprintf(stderr, "Inf divide");
	}
	else if (b->special_cases == ZERO)
	{
		if (a->special_cases == ZERO)
		{
			result->special_cases = NAN;
		}
		else
		{
			result->special_cases = INFINITY;
			result->sign = a->sign ^ b->sign;
			fprintf(stderr, "Division by zero");
		}
	}
	else if ((a->special_cases != NAN && b->special_cases == INFINITY) || a->special_cases == ZERO)
	{
		result->special_cases = ZERO;
	}
	else
	{
		result->exponent = a->exponent - b->exponent + MAN_BITS_AMOUNT - MAN_BITS_AMOUNT;
		result->mantissa = (a->mantissa << MAN_BITS_AMOUNT) / b->mantissa;
		result->sign = (a->sign + b->sign) % 2;
		result->format = a->format;
	}
}

int parse_number(uint32_t data, float_point_number *number)
{
#define MANTISSA_BITS ((number->format == 'f') ? 0x800000 : 0x400)
#define EXPONENT_BITS ((number->format == 'f') ? 0x100 : 0x20)
#define EXPONENT_BIAS ((number->format == 'f') ? 127 : 15)
#define SIGN_BIT ((number->format == 'f') ? 31 : 15)
#define MAX_SPECIAL_EXPONENT ((number->format == 'f') ? 128 : 16)

	if (number->format != 'f' && number->format != 'h')
	{
		return ERROR_DATA_INVALID;
	}

	number->mantissa = data % MANTISSA_BITS;
	number->exponent = (data / MANTISSA_BITS) % EXPONENT_BITS - EXPONENT_BIAS;
	number->sign = data >> SIGN_BIT;

	// Parse special cases of INF/NAN/ZERO
	if (number->exponent == -EXPONENT_BIAS)
	{
		number->special_cases = number->mantissa ? NORMAL : ZERO;
		number->exponent = number->mantissa ? -EXPONENT_BIAS : 0;
	}
	else if (number->exponent == MAX_SPECIAL_EXPONENT)
	{
		number->special_cases = number->mantissa ? NAN : INFINITY;
	}

	// handle subnormal numbers
	if (number->exponent == -EXPONENT_BIAS)
	{
		number->exponent++;
	}
	else
	{
		number->mantissa += MANTISSA_BITS;
	}

	if (number->mantissa == MANTISSA_BITS)
	{
		number->mantissa = 0;
	}

	normalize(number);
	return 0;
}

int print_number(const float_point_number *number)
{
#define MANTISSA_BITS ((number->format == 'f') ? 0x800000 : 0x400)
#define PRINT_BITS ((number->format == 'f') ? 6 : 3)
#define PRINT_OFFSET (number->format == 'f' ? 1 : 2)

	if (number->sign && (number->special_cases == NORMAL || number->special_cases == INFINITY))
	{
		putchar('-');
	}

	switch (number->special_cases)
	{
	case ZERO:
		printf("0x0.%0*lxp+0", PRINT_BITS, number->mantissa);
		break;
	case NAN:
		printf("nan");
		break;
	case INFINITY:
		printf("inf");
		break;
	default:
		printf("0x1.%0*lxp%+d", PRINT_BITS, (number->mantissa % MANTISSA_BITS) << PRINT_OFFSET, number->exponent);
		break;
	}

	return SUCCESS;
}

int main(int argc, char *argv[])
{
	char format;
	char operation;
	uint8_t rounding;

	uint32_t data = 0;
	uint8_t input_check = 0;

	float_point_number result = { 0, 0, 0, NORMAL, 0, 'f' };
	float_point_number a = { 0, 0, 0, NORMAL, 0, 'f' };
	float_point_number b = { 0, 0, 0, NORMAL, 0, 'f' };

	if (argc != 4 && argc != 6)
	{
		fprintf(stderr, "Invalid args amount\n");
		return ERROR_ARGUMENTS_INVALID;
	}

	input_check += (sscanf(argv[1], "%c", &format) && (format == 'f' || format == 'h'));
	input_check += (sscanf(argv[2], "%hhu", &rounding) && (-1 < rounding) && (rounding <= 3));
	input_check += sscanf(argv[3], "%x", &data);

	if (input_check != 3)
	{
		fprintf(stderr, "Invalid input\n");
		return ERROR_ARGUMENTS_INVALID;
	}

	a.format = format;
	parse_number(data, &a);

	if (argc == 6)
	{
		input_check += sscanf(argv[4], "%c", &operation);
		input_check += sscanf(argv[5], "%x", &data);
		if (input_check != 5)
		{
			fprintf(stderr, "Invalid input\n");
			return ERROR_ARGUMENTS_INVALID;
		}

		b.format = format;
		parse_number(data, &b);

		switch (operation)
		{
		case '+':
			add(&result, &a, &b);
			break;
		case '-':
			subtract(&result, &a, &b);
			break;
		case '*':
			multiply(&result, &a, &b);
			break;
		case '/':
			divide(&result, &a, &b);
			break;
		default:
			fprintf(stderr, "There is no operation\n");
			return ERROR_ARGUMENTS_INVALID;
		}
	}
	else
	{
		result = a;
	}

	normalize(&result);

	switch (rounding)
	{
	case 0:
		round_toward_zero(&result);
		break;
	case 1:
		round_toward_nearest_even(&result);
		break;
	case 2:
		round_toward_pos_inf(&result);
		break;
	case 3:
		round_toward_neg_inf(&result);
		break;
	}

	normalize(&result);
	overflow_check(&result);
	print_number(&result);
	return SUCCESS;
}
