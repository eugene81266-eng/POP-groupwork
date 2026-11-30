type pixel = Black | White

let row = [White; White; White; Black; Black; White; Black; Black; Black; Black]

let rle_encode (row: pixel list ) : int*pixel list = 
