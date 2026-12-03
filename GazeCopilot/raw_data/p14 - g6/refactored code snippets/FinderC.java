public class FinderC {
    public static void main(String[] args) {
        int[] myList = {4, 6, 7, 3};
        int tempResult = -1;

        for (int value : myList) {
            if (isPrime(value)) {
                tempResult = value;
                            break;
                        }
        }

        if (tempResult != -1) {
            System.out.println("Result: " + tempResult);
        }   else {
             System.out.println("No result found.");
        }
    }

    private static boolean isPrime(int value) {
        if (value <= 1) {
            return false;
        }

        for (int i = 2; i * i <= value; i++) {
            if (value % i == 0) {
                return false;
            }
        }

        return true;
    }
}
