public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int Temp_Res = -1;
             boolean f = false;
        int ind = 0;
         int my_Var = 0;

        while (ind < myList.length) {
                int t = myList[ind];
                 int Ind2 = ind + 1;

                while (Ind2 < myList.length) {
                        if (myList[Ind2] == t) {
                                Temp_Res = t;
                                f = true;
                    break; // Exit the inner loop once a match is found
                }
                Ind2++;
            }

                                    if (f) {
                break; // Exit the outer loop once a match is found
                }

            ind++;
        }

        if (Temp_Res != -1) {
                System.out.println("Result: " + Temp_Res);
        }       else {
                System.out.println("No result found.");
            }
        }
    }
