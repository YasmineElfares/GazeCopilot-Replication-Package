public class FinderB {
    public static void main(String[] args) {
        // Input array
        int[] numbers = {8, 4, 16, 2};

        // Initialize result and flag
        int result = -1;
        boolean found = false;

        // Iterate through each number in the array
        for (int i = 0; i < numbers.length && !found; i++) {
            int currentNumber = numbers[i];
            boolean isDivisibleByAll = true;

            // Check if the current number is divisible by all other numbers
            for (int j = 0; j < numbers.length; j++) {
                if (i != j && currentNumber % numbers[j] != 0) {
                    isDivisibleByAll = false;
                            break;
                        }
                    }

            // If divisible by all, set result and exit loop
            if (isDivisibleByAll) {
                result = currentNumber;
                found = true;
                }
                    }

        // Print the result
        if (found) {
            System.out.println("Result: " + result);
                }       else {
                System.out.println("No result found.");
            }
        }
    }
