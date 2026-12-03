public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};
            int result = findDivisibleValue(myList);

            if (result != -1) {
                System.out.println("Result: " + result);
                }       else {
                System.out.println("No result found.");
            }
        }

        private static int findDivisibleValue(int[] myList) {
            for (int i = 0; i < myList.length; i++) {
                int currentValue = myList[i];
                if (isDivisibleByAll(currentValue, myList, i)) {
                    return currentValue;
                }
            }
            return -1;
        }

        private static boolean isDivisibleByAll(int value, int[] myList, int currentIndex) {
            for (int j = 0; j < myList.length; j++) {
                if (j != currentIndex && value % myList[j] != 0) {
                    return false;
                }
            }
            return true;
    }
}
