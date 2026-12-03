public class FinderB {
    public static void main(String[] args) {
        int[] numbers = {8, 4, 16, 2};
        int result = -1;
        boolean found = false;

        for (int i = 0; i < numbers.length; i++) {
            int currentNumber = numbers[i];
            boolean isDivisibleByAll = true;

            for (int j = 0; j < numbers.length; j++) {
                if (i != j && currentNumber % numbers[j] != 0) {
                    isDivisibleByAll = false;
                    break;
                }
            }

            if (isDivisibleByAll) {
                result = currentNumber;
                found = true;
                break;
            }
        }

        if (found) {
            System.out.println("Result: " + result);
        } else {
            System.out.println("No result found.");
        }
    }
}