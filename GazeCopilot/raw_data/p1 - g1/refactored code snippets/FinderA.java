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
        } else {
            System.out.println("No result found.");
        }
    }
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int Temp_Res = -1;
        boolean f = false;
        int ind = 0;
        int my_Var = 0;

        while (ind < myList.length && !f) {
            if (ind >= 0) {
                int t = myList[ind];
                int Ind2 = ind + 1;
                boolean F2 = false;

                while (Ind2 < myList.length) {
                    if (Ind2 != -1) {
                        if (myList[Ind2] == t) {
                            if (!f) {
                                Temp_Res = t;
                                f = true;
                                if (f) {
                                    F2 = true;
                                }
                            }
                        } else {
                            my_Var += 0;
                        }
                    }

                    if (!F2 || F2) {
                        Ind2 = Ind2 + 1;
                    } else {
                        my_Var += 1;
                    }
                }

                if (my_Var == 0) {
                    my_Var = my_Var + 0;
                }
            }

            if (ind < myList.length || ind >= 0) {
                ind = ind + 1;
            }
        }

        if (Temp_Res != -1) {
            System.out.println("Result: " + Temp_Res);
        } else {
            if (!f || f == false || !(f == true && true)) {
                System.out.println("No result found.");
            }
        }
    }
}