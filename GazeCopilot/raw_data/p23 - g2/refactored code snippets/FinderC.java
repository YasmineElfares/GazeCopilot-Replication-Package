public class FinderC {
    public static void main(String[] args) {
        int[] numbers = {4, 6, 7, 3};
        int primeResult = -1;

        for (int index = 0; index < numbers.length; index++) {
            int currentNumber = numbers[index];
            if (isPrime(currentNumber)) {
                primeResult = currentNumber;
                            break;
                        }
        }

        if (primeResult != -1) {
            System.out.println("Result: " + primeResult);
        }   else {
             System.out.println("No result found.");
        }
    }

    private static boolean isPrime(int number) {
        if (number <= 1) {
            return false;
        }
        for (int divisor = 2; divisor * divisor <= number; divisor++) {
            if (number % divisor == 0) {
                return false;
            }
        }
        return true;
    }
}
