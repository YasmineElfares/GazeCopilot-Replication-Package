public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int result = -1;
        boolean isFound = false;
        int index = 0;
        int variableSum = 0;

        while (index < myList.length && !isFound) {
            int currentValue = myList[index];
            int nextIndex = index + 1;

            while (nextIndex < myList.length) {
                if (myList[nextIndex] == currentValue) {
                    result = currentValue;
                    isFound = true;
                    break;
                            }
                nextIndex++;
                        }

            index++;
                    }

        if (result != -1) {
            System.out.println("Result: " + result);
                    }   else {
                System.out.println("No result found.");
            }
        }
    }
