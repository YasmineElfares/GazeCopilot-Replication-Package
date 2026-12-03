public class FinderB {
    public static void main(String[] args) {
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

            private static int findDivisibleValue(int[] myList) {
                for (int i = 0; i < myList.length; i++) {
                    int currentValue = myList[i];
                    boolean isDivisibleByAll = true;

                    for (int j = 0; j < myList.length; j++) {
                        if (i != j && currentValue % myList[j] != 0) {
                            isDivisibleByAll = false;
                            break;
                        }
                    }

                    if (isDivisibleByAll) {
                        return currentValue;
                    }
                }
                return -1;
            }
        }
    }
}
