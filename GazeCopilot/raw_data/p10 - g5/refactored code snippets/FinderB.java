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
        // Iterate through each number in the array
        for (int i = 0; i < numbers.length; i++) {
            int currentNumber = numbers[i];
            // Assume the current number is divisible by all other numbers
            boolean isDivisibleByAll = true;

            // Check divisibility with all other numbers in the array
            for (int j = 0; j < numbers.length; j++) {
                // Skip comparison with itself and check divisibility
                if (i != j && currentNumber % numbers[j] != 0) {
                    isDivisibleByAll = false; // Mark as not divisible
                    break; // Exit the loop early if not divisible
                }
            }

            if (isDivisibleByAll) {
                return currentNumber;
            }
        }
        return -1;
    }
}
