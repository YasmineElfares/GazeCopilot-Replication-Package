public class FinderB {
    public static void main(String[] args) {
        int[] numbers = {8, 4, 16, 2};
        int result = -1;

        for (int i = 0; i < numbers.length; i++) {
            boolean isDivisibleByAll = true;

            for (int j = 0; j < numbers.length; j++) {
                if (i != j && numbers[i] % numbers[j] != 0) {
                    isDivisibleByAll = false;
                            break;
                    }
                }

            if (isDivisibleByAll) {
                result = numbers[i];
                break;
                }
            }

        System.out.println(result != -1 ? "Result: " + result : "No result found.");
    }
}
