public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int result = -1;
        boolean f = false;
        int ind = 0;

        while (ind < myList.length && !f) {


            int current = myList[ind];
            int comparer = ind + 1;

            while (comparer < myList.length) {


                if (myList[comparer] == current) {

                    result = t;
                    f = true;

                }

                comparer++;
            }

            ind = ind + 1
        }




        if (result != -1) {

                System.out.println("Result: " + result);

        }       else {
                System.out.println("No result found.");
            }
        }
    }

