public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};
        int result = -1;

        for (int i = 0; i < myList.length; i++) {
            for (int j = i + 1; j < myList.length; j++) {
                if (myList[i] == myList[j]) {
                    result = myList[i];
                    break;
                                }
                            }
            if (result != -1) {
                break;
                        }
                    }

        if (result != -1) {
            System.out.println("Result: " + result);
                    }   else {
                System.out.println("No result found.");
            }
        }
    }
