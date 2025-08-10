
#define _POSIX_C_SOURCE 200809
#include<stdlib.h>
#include<math.h>
#include <stdio.h>
#include <string.h>

//alocate memory for matrix
double** allocate_for_matrix(int rows, int cols){
    if (rows <= 0 || cols <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** p = (double**)malloc(rows * sizeof(double *));
    if (p == NULL) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    for(int i=0; i<rows; i++){
        p[i] = (double*)malloc(cols * sizeof(double));
        if (p[i] == NULL) {
        printf("An Error Has Occurred\n");
            // free the memory that we allocated
            for (int j = 0; j < i; j++) {
                free(p[j]);
                
            }
            free(p);
            return NULL;
        }
    }
    return p;
}
// Free the memory allocated for the matrix
void free_matrix(int rows, double** matrix)
{
    if (matrix == NULL) return;
    for(int i = 0; i < rows; i++){
        if(matrix[i]!= NULL)
            free(matrix[i]);
    }
    free(matrix);
}

double compute_squared_euclidean_distance(double* x, double* y, int d){
    if (x == NULL || y == NULL || d <= 0) {
        printf("An Error Has Occurred\n");
        return -1.0;
    }
    double res =0;
    for(int i=0; i < d; i++){
        res += (x[i] - y[i]) * (x[i] - y[i]);
    }
    return res;
}
    
double** compute_sym(double** X, int n, int d){
    if (X == NULL || n <= 0 || d <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** A = allocate_for_matrix(n,n);
    if (A == NULL) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    for(int i = 0; i < n; i++){
        for(int j =0 ; j < n ; j++){
            if(i == j){
                A[i][j] =0;
            }
            else{
                A[i][j] = exp(-compute_squared_euclidean_distance(X[i],X[j],d)/2);
           }
        }
    }
    return A;
}
//sum row in matrix
double sum_row(double** A, int n, int row){
    if (A == NULL || row < 0 || row >= n || n <= 0) {
        printf("An Error Has Occurred\n");
        return 0.0;
    }
    double sum = 0;
    for(int j=0; j < n; j++){
        sum += A[row][j];
    }
    return sum;
}

double** compute_ddg(double** A, int n){
    if (A == NULL || n <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** D = allocate_for_matrix(n,n);
    if (D == NULL) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    for(int i =0; i < n; i++){
        double sum = sum_row(A, n, i); // Compute sum once
        for(int j=0; j < n; j++){
            if(i == j){
                D[i][j] = sum; 
            }
            else{
                D[i][j] = 0;
            }
        }
    }

    return D;
}


double** multiply_matrices(double** res, double** A, double** D, int rows1, int cols1, int cols2) {
    if (res == NULL || A == NULL || D == NULL || rows1 <= 0 || cols1 <= 0 || cols2 <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    for (int i = 0; i < rows1; i++) {
        for (int j = 0; j < cols2; j++) {
            double value_of_res_ij = 0; // Initialize inside inner loop
            for (int k = 0; k < cols1; k++) {
                value_of_res_ij += A[i][k] * D[k][j];
            }
            res[i][j] = value_of_res_ij;
        }
    }
    return res;
}

double** compute_norm(double** A, double** D, int n){

    if (A == NULL || D == NULL || n <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }


    double** W = allocate_for_matrix(n,n);
    if (W == NULL) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** D_inv_sqrt = allocate_for_matrix(n,n);
    if (D_inv_sqrt == NULL) {
        printf("An Error Has Occurred\n");
        free_matrix(n, W);
        return NULL;
    }
    for(int i = 0; i<n; i++){
        for(int j = 0; j < n; j++){
            D_inv_sqrt[i][j] = (i == j && D[i][i] > 0) ? 1.0 / sqrt(D[i][i]) : 0.0; // compute D_inv_sqrt
        }
    }
    W = multiply_matrices(W, A, D_inv_sqrt, n, n, n);
    W = multiply_matrices(W, W, D_inv_sqrt, n, n, n);
    free_matrix(n, D_inv_sqrt);
    return W;
}


//counting the number of lines in the file
int num_of_points_from_file(char* file_name){
    FILE *fp = fopen(file_name, "r");
    if (fp == NULL) {
        printf("An Error Has Occurred\n");
        return 0;
    }
    int count = 0;
    char *line = NULL;
    size_t len = 0;
    while (getline(&line, &len, fp) != -1){
        if (line[0] == '\n' || line[0] == '\r' || line[0] == '\0') {
            /* Skip empty lines */
            continue;
        }  
        
        count++;
       
    }
    free(line);
    fclose(fp);
    return count;
}

/* Count the number of dimensions in a line (number of commas + 1) */
int count_dimensions(char* file_name) {
    FILE *fp = fopen(file_name, "r");
    if (fp == NULL) {
        printf("An Error Has Occurred\n");
        return 0;
    }
    char *line = NULL;
    size_t len = 0;
    ssize_t read = getline(&line, &len, fp);
    if (read == -1) {
        printf("An Error Has Occurred\n");
        free(line);
        fclose(fp);
        return 0;
    }
    int count = 1;
    for (int i = 0; line[i] != '\0' && line[i] != '\n'; i++) {
        if (line[i] == ',') {
            count++;
        }
    }
    free(line);
    fclose(fp);
    return count;
}


//reading the data from the file and trasfer it to matrix which every row is a point and its cordinates is the cols
double** reading_data_points_to_matrix(char* file_name, int num_of_points, int d){
    FILE *fp = fopen(file_name, "r");
    if (fp == NULL) {
        printf("An Error Has Occurred\n");
        return NULL;
    }

    double** res = allocate_for_matrix(num_of_points, d);
    if (res == NULL) {
        fclose(fp);
        return NULL;
    }

    char *line = NULL;;
    size_t len = 0;
    
    for(int i =0; i < num_of_points; i++){
        ssize_t read = getline(&line, &len, fp);
        if(read == -1){
            printf("An Error Has Occurred\n");
            free_matrix(num_of_points, res);
            free(line);
            fclose(fp);
            return NULL;
        }

        char *token = strtok(line, ",");
        for(int j=0; j < d; j++){
            if (token != NULL) {
                res[i][j] = atof(token);
                if (isnan(res[i][j])) {
                    printf("An Error Has Occurred\n");
                    free_matrix(num_of_points, res);
                    free(line);
                    fclose(fp);
                    return NULL;
                }
                token = strtok(NULL, ",");
            }
            else{
                printf("An Error Has Occurred\n");
                free_matrix(num_of_points, res);
                free(line);
                fclose(fp);
                return NULL;
            }
        }
    }
    
    free(line);
    fclose(fp);
    return res;
}


//print matrix
void printMatrix(double** matrix, int rows, int cols){
    if (matrix == NULL || rows <= 0 || cols <= 0) {
        printf("An Error Has Occurred\n");
        return;
    }
    for(int i =0; i<rows; i++){
        for(int j=0; j < cols; j++){
            printf("%.4f", matrix[i][j]);
            if(j<cols-1){
                printf("%c", ',');//spaces between the numbers in each row
            }
        }
        printf("\n");//end of line
    }
}

//return new copy matrix of src
double** copy_matrix(double** src, int rows, int cols)
{
    if(src == NULL  || rows <= 0 || cols <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** dest = allocate_for_matrix(rows, cols);
    if (dest == NULL){
        
        return NULL;
    }
    for(int i=0; i<rows; i++){
        for(int j=0;j<cols; j++){
            dest[i][j] = src[i][j];
        }
    }
    return dest;
}

double compute_frobenius_norm_squared(double** M1, double** M2, int rows, int cols){

    if(M1== NULL || M2 == NULL || rows <= 0 || cols <= 0){
        printf("An Error Has Occurred\n");
        return -1;
    }

    double sum = 0.0;
    for(int i=0 ; i<rows; i++){
        for(int j=0; j<cols; j++){
            sum += (M1[i][j]-M2[i][j])*(M1[i][j]-M2[i][j]);
        }
    }
    return sum;

}


double** compute_symnmf(double** W, double** H_initial, int n, int k, double beta, int max_iter, double epsilon) {
    if (W == NULL || H_initial == NULL || n <= 0 || k <= 0 || beta < 0 || max_iter <= 0 || epsilon <= 0) {
        printf("An Error Has Occurred\n");
        return NULL;
    }
    double** H_current = copy_matrix(H_initial, n, k);
    if (H_current == NULL) {
        return NULL;
    }
    double** H_new = allocate_for_matrix(n, k);
    if (H_new == NULL) {
        free_matrix(n, H_current);
        return NULL;
    }
    for (int t = 0; t < max_iter; t++) {
        double** H_old = copy_matrix(H_current, n, k);
        if (H_old == NULL) {
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        double** WH = allocate_for_matrix(n, k);
        if (WH == NULL) {
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        WH = multiply_matrices(WH, W, H_current, n, n, k);
        if (WH == NULL) {
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        double** HHT = allocate_for_matrix(n, n);
        if (HHT == NULL) {
            free_matrix(n, WH);
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        for (int i = 0; i < n; i++) {
            for (int j = 0; j < n; j++) {
                double sum = 0.0;
                for (int l = 0; l < k; l++) {
                    sum += H_current[i][l] * H_current[j][l];
                }
                HHT[i][j] = sum;
            }
        }
        double** HHTH = allocate_for_matrix(n, k);
        if (HHTH == NULL) {
            free_matrix(n, HHT);
            free_matrix(n, WH);
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        HHTH = multiply_matrices(HHTH, HHT, H_current, n, n, k);
        if (HHTH == NULL) {
            free_matrix(n, HHT);
            free_matrix(n, WH);
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        for (int i = 0; i < n; i++) {
            for (int j = 0; j < k; j++) {
                double denominator = HHTH[i][j] + 1e-10;
                H_new[i][j] = H_current[i][j] * (1.0 - beta + beta * WH[i][j] / denominator);
                if (isnan(H_new[i][j])) {
                    free_matrix(n, HHTH);
                    free_matrix(n, HHT);
                    free_matrix(n, WH);
                    free_matrix(n, H_old);
                    free_matrix(n, H_new);
                    free_matrix(n, H_current);
                    printf("An Error Has Occurred\n");
                    return NULL;
                }
            }
        }
        double norm = compute_frobenius_norm_squared(H_new, H_old, n, k);
        if (norm < 0) {
            free_matrix(n, HHTH);
            free_matrix(n, HHT);
            free_matrix(n, WH);
            free_matrix(n, H_old);
            free_matrix(n, H_new);
            free_matrix(n, H_current);
            return NULL;
        }
        if (norm < epsilon) {
            free_matrix(n, HHTH);
            free_matrix(n, HHT);
            free_matrix(n, WH);
            free_matrix(n, H_old);
            break;
        }
        double** temp = H_current;
        H_current = copy_matrix(H_new, n, k);
        free_matrix(n, temp);
        free_matrix(n, HHTH);
        free_matrix(n, HHT);
        free_matrix(n, WH);
        free_matrix(n, H_old);
    }
    free_matrix(n, H_new);
    return H_current;
}

int main(int argc, char *argv[]){
    if (argc != 3) {
        printf("An Error Has Occurred\n");
        return 1;
    }

    char* goal = argv[1];
    FILE *fp = fopen(argv[2], "r");
    //checking that the file is valid
    if (!fp) {
        printf("An Error Has Occurred\n");
        return 1;
    }

    fclose(fp);

    int rows = num_of_points_from_file(argv[2]);//number of row in the matrix is the number of points
    if (rows == 0) {
        printf("An Error Has Occurred\n");
        return 1;
    }
    int d = count_dimensions(argv[2]);
    if (d == 0) {
        printf("An Error Has Occurred\n");
        return 1;
    }
    double** X = reading_data_points_to_matrix(argv[2] , rows, d);
    if (X == NULL) {
        printf("An Error Has Occurred\n");
        return 1;
    }
    if(!strcmp(goal, "sym")){
        double** A = compute_sym(X, rows, d);
        if (A == NULL) {
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        
        printMatrix(A, rows, rows);


        free_matrix(rows, A);
        free_matrix(rows, X);
        return 0;
    }

    else if(!strcmp(goal, "ddg")){
        double** A = compute_sym(X, rows, d);
        if (A == NULL) {
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        double** D = compute_ddg(A, rows);
        if (D == NULL) {
            free_matrix(rows, A);
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        printMatrix(D, rows, rows);

        //free all the allocated memory
        free_matrix(rows, D);
        free_matrix(rows, A);
        free_matrix(rows, X);
        
        return 0;
    }

    else if(!strcmp(goal, "norm")){
        double** A = compute_sym(X, rows, d);
        if (A == NULL) {
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        double** D = compute_ddg(A, rows);
        if (D == NULL) {
            free_matrix(rows, A);
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        double** W = compute_norm(A, D, rows);
        if (W == NULL) {
            free_matrix(rows, D);
            free_matrix(rows, A);
            free_matrix(rows, X);
            printf("An Error Has Occurred\n");
            return 1;
        }
        printMatrix(W, rows, rows);

        //free all the allocated memory
        free_matrix(rows, W);
        free_matrix(rows, D);
        free_matrix(rows, A);
        free_matrix(rows, X);
        
        return 0;
    }
    else {
        printf("An Error Has Occurred\n");
        free_matrix(rows, X);
        return 1;
    }
}























