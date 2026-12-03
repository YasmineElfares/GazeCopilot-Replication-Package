public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};

        int result = -1;
        boolean found = false;
        int index = 0;

        while (index < myList.length && !found) {
            int currentValue = myList[index];
            boolean isDivisibleByAll = true;

            for (int i = 0; i < myList.length; i++) {
                if (index != i && currentValue % myList[i] != 0) {
                    isDivisibleByAll = false;
                            break;
                        }
                    }

            if (isDivisibleByAll) {
                result = currentValue;
                found = true;
                }

            index++;
                    }

        if (found && result != -1) {
            System.out.println("Result: " + result);
                }       else {
                System.out.println("No result found.");
            }
        }
    }
