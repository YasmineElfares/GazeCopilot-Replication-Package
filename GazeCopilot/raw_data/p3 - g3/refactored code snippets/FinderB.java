public class FinderB {
    public static void main(String[] args) {
        int[] numbers = {8, 4, 16, 2};
        int result = findDivisibleNumber(numbers);

        if (result != -1) {
            System.out.println("Result: " + result);
        } else {
            System.out.println("No result found.");
        }
    }

    private static int findDivisibleNumber(int[] numbers) {
        for (int i = 0; i < numbers.length; i++) {
            if (isDivisibleByAll(numbers, i)) {
                return numbers[i];
            }
        }
        return -1;
    }

    private static boolean isDivisibleByAll(int[] numbers, int currentIndex) {
        int currentNumber = numbers[currentIndex];
        for (int j = 0; j < numbers.length; j++) {
            if (j != currentIndex && currentNumber % numbers[j] != 0) {
                return false;
            }
        }
        return true;
    }
}
