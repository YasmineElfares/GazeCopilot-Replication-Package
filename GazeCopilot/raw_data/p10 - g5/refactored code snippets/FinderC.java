public class FinderC {
    public static void main(String[] args) {
        int[] myList = {4, 6, 7, 3};
        int primeResult = findFirstPrime(myList);

        if (primeResult != -1) {
            System.out.println("Result: " + primeResult);
        }   else {
             System.out.println("No result found.");
        }
    }

    private static int findFirstPrime(int[] numbers) {
        for (int number : numbers) {
            if (isPrime(number)) {
                return number;
            }
        }
        return -1;
    }

    private static boolean isPrime(int number) {
        if (number <= 1) {
            return false;
        }
        // Loop through potential divisors from 2 up to the square root of the number
        for (int i = 2; i * i <= number; i++) {
            // If the number is divisible by any i, it is not prime
            if (number % i == 0) {
                return false;
            }
        }
        // If no divisors are found, the number is prime
        return true;
    }
}
