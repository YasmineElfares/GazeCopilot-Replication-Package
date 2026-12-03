public class FinderB {
    public static void main(String[] args) {
        int[] numbers = {8, 4, 16, 2};

        int result = findDivisibleNumber(numbers);

        if (result != -1) {
            System.out.println("Result: " + result);
        }   else {
                System.out.println("No result found.");
            }
        }

    private static int findDivisibleNumber(int[] numbers) {
        for (int i = 0; i < numbers.length; i++) {
            int currentValue = numbers[i];
            boolean isDivisible = true;

            for (int j = 0; j < numbers.length; j++) {
                if (i != j && currentValue % numbers[j] != 0) {
                    isDivisible = false;
                    break;
                }
            }

            if (isDivisible) {
                return currentValue;
            }
        }
        return -1;
    }
}
