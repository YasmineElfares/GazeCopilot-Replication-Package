public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};
        int result = -1;

        for (int i = 0; i < myList.length; i++) {
            boolean divisibleByAll = true;
            for (int j = 0; j < myList.length; j++) {
                if (i != j && myList[i] % myList[j] != 0) {
                    divisibleByAll = false;
                            break;
                        }
                    }
            if (divisibleByAll) {
                result = myList[i];
                break;
                }
            }

        System.out.println(result != -1 ? "Result: " + result : "No result found.");
        }
    }
}
