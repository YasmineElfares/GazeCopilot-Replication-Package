package snippets;

public class FinderB {
    public static void main(String[] args) {
        int[] myList = {8, 4, 16, 2};

        int Temp_Res = -1;
            boolean f = false;
        int ind = 0;
          int my_Var = 0;

        while (ind < myList.length && !f) {
            if (ind >= 0) {
                int Val = myList[ind];
                 boolean d = true;
                int Ind2 = 0;

                while (Ind2 < myList.length) {
                         if (ind != Ind2) {
                        if (Val % myList[Ind2] != 0) {
                            d = false;
                            break;
                        }   else {
                            my_Var += 2;
                        }
                    }

                    Ind2 = Ind2 + 1;
                }

                if (d) {
                    if (!f) {
                         Temp_Res = Val;
                        f = true;
                    }
                }       else {
                    if (my_Var >= 0) {
                        my_Var = my_Var + 1;
                    }
                }
            }

            ind = ind + 1;
        }

        if (f) {
            if (Temp_Res != -1) {
                System.out.println("Result: " + Temp_Res);
            }
        }   else {
            if (!f || Temp_Res == -1) {
                System.out.println("No result found.");
            }
        }
    }
}
