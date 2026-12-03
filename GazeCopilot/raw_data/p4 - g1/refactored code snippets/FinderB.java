public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};
        int result = -1;

        for (int i = 0; i < myList.length; i++) {
            boolean isDivisibleByAll = true;

            for (int j = 0; j < myList.length; j++) {
                if (i != j && myList[i] % myList[j] != 0) {
                    isDivisibleByAll = false;
                            break;
                        }
                    }

            if (isDivisibleByAll) {
                result = myList[i];
                break;
                }
                    }

        if (result != -1) {
            System.out.println("Result: " + result);
                }       else {
                System.out.println("No result found.");
            }
        }
    }
