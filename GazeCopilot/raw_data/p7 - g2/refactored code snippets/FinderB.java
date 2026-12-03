public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};
        int result = findDivisibleElement(myList);

        if (result != -1) {
            System.out.println("Result: " + result);
        }   else {
                System.out.println("No result found.");
            }
        }

    private static int findDivisibleElement(int[] myList) {
        for (int i = 0; i < myList.length; i++) {
            int current = myList[i];
            boolean isDivisibleByAll = true;

            for (int j = 0; j < myList.length; j++) {
                if (i != j && current % myList[j] != 0) {
                    isDivisibleByAll = false;
                    break;
                }
            }

            if (isDivisibleByAll) {
                return current;
            }
        }
        return -1;
    }
}
