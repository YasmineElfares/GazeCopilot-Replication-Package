public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};
        int result = findDivisibleValue(myList);

        if (result != -1) {
            System.out.println("Result: " + result);
        }   else {
                System.out.println("No result found.");
            }
        }

    private static int findDivisibleValue(int[] array) {
        for (int i = 0; i < array.length; i++) {
            boolean isDivisible = true;

            for (int j = 0; j < array.length; j++) {
                if (i != j && array[i] % array[j] != 0) {
                    isDivisible = false;
                    break;
                }
            }

            if (isDivisible) {
                return array[i];
            }
        }
        return -1;
    }
}
