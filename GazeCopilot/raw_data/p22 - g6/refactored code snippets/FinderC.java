public class FinderC {
    public static void main(String[] args) {
        int[] myList = {4, 6, 7, 3};
        int result = findFirstPrime(myList);

        if (result != -1) {
            System.out.println("Result: " + result);
        }   else {
             System.out.println("No result found.");
        }
    }

    private static int findFirstPrime(int[] array) {
        for (int value : array) {
            if (isPrime(value)) {
                return value;
            }
        }
        return -1;
}

    private static boolean isPrime(int number) {
        if (number <= 1) {
            return false;
        }
        for (int i = 2; i * i <= number; i++) {
            if (number % i == 0) {
                return false;
            }
        }
        return true;
    }
}