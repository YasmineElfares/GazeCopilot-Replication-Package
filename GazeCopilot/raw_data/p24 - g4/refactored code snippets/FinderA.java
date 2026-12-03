public class FinderA {
    public static void main(String[] args) {
        int[] numbers = {8, 3, 1, 4, 2, 3};
        int result = -1;
        boolean found = false;

        for (int i = 0; i < numbers.length && !found; i++) {
            int currentNumber = numbers[i];

            for (int j = i + 1; j < numbers.length; j++) {
                if (numbers[j] == currentNumber) {
                    result = currentNumber;
                    found = true;
                    break;
                }
            }
        }

        if (result != -1) {
            System.out.println("Result: " + result);
        }
        else
        {
            System.out.println("No result found.");
        }
    }
}
