public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int result = findFirstDuplicate(myList);

        if (result != -1) {
            System.out.println("Result: " + result);
                    }   else {
                System.out.println("No result found.");
            }
        }

    private static int findFirstDuplicate(int[] array) {
        for (int i = 0; i < array.length; i++) {
            for (int j = i + 1; j < array.length; j++) {
                if (array[i] == array[j]) {
                    return array[i];
                }
            }
        }
        return -1;
    }
}
