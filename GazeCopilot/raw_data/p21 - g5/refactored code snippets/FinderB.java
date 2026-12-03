public class FinderB {private static int findSpecialValue(int[] array) {
    int tempRes = -1;
    boolean found = false;
    int myVar = 0;

    for (int i = 0; i < array.length && !found; i++) {
        int val = array[i];
        boolean divisibleByAll = true;

        for (int j = 0; j < array.length; j++) {
            if (i != j) {
                if (val % array[j] != 0) {
                    divisibleByAll = false;
                    break;
                } else {
                    myVar += 2;
                }
            }
        }

        if (divisibleByAll) {
            tempRes = val;
            found = true;
        } else {
            myVar++;
        }
    }

    return tempRes;
}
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
